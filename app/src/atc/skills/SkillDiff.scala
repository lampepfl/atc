package atc.skills

import atc.TextFiles

import scala.collection.mutable

/** Semantic line kind for rendering colored content/diff previews in skill approval prompts. */
enum DiffLineKind:
  case Hunk, Context, Added, Removed

final case class SkillDiffLine(kind: DiffLineKind, text: String)

/** Pure unified-diff builder for skill approval previews. */
private[skills] object SkillDiff:
  private val ContextLines = 2
  private val MaxLcsCells = 250_000L

  /** Compute a clean unified diff (with context hunks) between `oldText` and `newText`.
    * Uses an exact LCS line diff for normal-sized skill files and falls back to a
    * prefix/suffix diff if the DP table would exceed [[MaxLcsCells]]. */
  def diffLines(oldText: String, newText: String): (Int, Int, List[SkillDiffLine]) =
    val a = TextFiles.splitLines(oldText).lines.toVector
    val b = TextFiles.splitLines(newText).lines.toVector
    val minLen = math.min(a.size, b.size)
    var prefix = 0
    while prefix < minLen && a(prefix) == b(prefix) do prefix += 1
    var suffix = 0
    while suffix < minLen - prefix && a(a.size - 1 - suffix) == b(b.size - 1 - suffix) do suffix += 1

    val aMid = a.slice(prefix, a.size - suffix)
    val bMid = b.slice(prefix, b.size - suffix)
    if aMid.isEmpty && bMid.isEmpty then
      (0, 0, List(SkillDiffLine(DiffLineKind.Hunk, "@@ line endings or final newline changed @@")))
    else
      val edits: Vector[(Char, String)] =
        val midEdits =
          if aMid.size.toLong * bMid.size.toLong <= MaxLcsCells then lcsEdits(aMid, bMid)
          else aMid.map('-' -> _) ++ bMid.map('+' -> _)
        a.take(prefix).map('=' -> _) ++ midEdits ++ a.takeRight(suffix).map('=' -> _)

      val added = edits.count(_._1 == '+')
      val removed = edits.count(_._1 == '-')
      val hunks = buildUnifiedHunks(edits, ContextLines)
      (added, removed, hunks)

  private def lcsEdits(a: Vector[String], b: Vector[String]): Vector[(Char, String)] =
    val m = a.size
    val n = b.size
    val dp = Array.tabulate(m + 1)(_ => new Array[Int](n + 1))
    var i = m - 1
    while i >= 0 do
      var j = n - 1
      while j >= 0 do
        dp(i)(j) =
          if a(i) == b(j) then dp(i + 1)(j + 1) + 1
          else math.max(dp(i + 1)(j), dp(i)(j + 1))
        j -= 1
      i -= 1
    val out = Vector.newBuilder[(Char, String)]
    var ai = 0
    var bi = 0
    while ai < m || bi < n do
      if ai < m && bi < n && a(ai) == b(bi) then
        out += ('=' -> a(ai))
        ai += 1
        bi += 1
      else if ai < m && (bi == n || dp(ai + 1)(bi) >= dp(ai)(bi + 1)) then
        out += ('-' -> a(ai))
        ai += 1
      else
        out += ('+' -> b(bi))
        bi += 1
    out.result()

  private def buildUnifiedHunks(edits: Vector[(Char, String)], context: Int): List[SkillDiffLine] =
    // Track 1-based (oldLine, newLine) at each edit index so hunk headers are exact.
    val oldPos = new Array[Int](edits.size + 1)
    val newPos = new Array[Int](edits.size + 1)
    var ol = 1
    var nl = 1
    var k = 0
    while k < edits.size do
      oldPos(k) = ol
      newPos(k) = nl
      edits(k)._1 match
        case '=' => ol += 1; nl += 1
        case '-' => ol += 1
        case '+' => nl += 1
      k += 1
    oldPos(edits.size) = ol
    newPos(edits.size) = nl

    val changedIndices = edits.indices.filter(idx => edits(idx)._1 != '=')
    if changedIndices.isEmpty then Nil
    else
      // Merge overlapping or adjacent context windows into contiguous hunks.
      val ranges = mutable.ArrayBuffer[(Int, Int)]()
      changedIndices.foreach: idx =>
        val start = math.max(0, idx - context)
        val end = math.min(edits.size - 1, idx + context)
        if ranges.nonEmpty && start <= ranges.last._2 + 1 then
          val (prevStart, prevEnd) = ranges.last
          ranges.update(ranges.size - 1, (prevStart, math.max(prevEnd, end)))
        else ranges += (start -> end)

      val out = List.newBuilder[SkillDiffLine]
      ranges.foreach: (start, end) =>
        val slice = edits.slice(start, end + 1)
        val oldCount = slice.count(e => e._1 == '=' || e._1 == '-')
        val newCount = slice.count(e => e._1 == '=' || e._1 == '+')
        val oldStart = if oldCount == 0 then math.max(0, oldPos(start) - 1) else oldPos(start)
        val newStart = if newCount == 0 then math.max(0, newPos(start) - 1) else newPos(start)
        out += SkillDiffLine(DiffLineKind.Hunk, s"@@ -$oldStart,$oldCount +$newStart,$newCount @@")
        slice.foreach: (op, line) =>
          op match
            case '=' => out += SkillDiffLine(DiffLineKind.Context, line)
            case '-' => out += SkillDiffLine(DiffLineKind.Removed, line)
            case '+' => out += SkillDiffLine(DiffLineKind.Added, line)
      out.result()

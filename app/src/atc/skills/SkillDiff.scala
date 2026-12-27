package atc.skills

import atc.LineChanges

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
    val LineChanges(prefix, aMid, bMid, suffix) = LineChanges.between(oldText, newText)
    if aMid.isEmpty && bMid.isEmpty then
      (0, 0, List(SkillDiffLine(DiffLineKind.Hunk, "@@ line endings or final newline changed @@")))
    else
      val edits: Vector[(Char, String)] =
        val midEdits =
          if aMid.size.toLong * bMid.size.toLong <= MaxLcsCells then lcsEdits(aMid, bMid)
          else aMid.map('-' -> _) ++ bMid.map('+' -> _)
        prefix.map('=' -> _) ++ midEdits ++ suffix.map('=' -> _)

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
    // Merge overlapping context windows. Outside hunks every line is unchanged,
    // so both line numbers advance by the same amount.
    val out = List.newBuilder[SkillDiffLine]
    var oldLine = 1
    var newLine = 1
    var cursor = 0
    var change = edits.indexWhere(_._1 != '=')
    while change >= 0 do
      val start = (change - context).max(0)
      var until = (change + context + 1).min(edits.size)
      change = edits.indexWhere(_._1 != '=', change + 1)
      while change >= 0 && change - context <= until do
        until = (change + context + 1).min(edits.size)
        change = edits.indexWhere(_._1 != '=', change + 1)

      oldLine += start - cursor
      newLine += start - cursor
      val hunk = edits.slice(start, until)
      val oldCount = hunk.count(_._1 != '+')
      val newCount = hunk.count(_._1 != '-')
      val oldStart = if oldCount == 0 then oldLine - 1 else oldLine
      val newStart = if newCount == 0 then newLine - 1 else newLine
      out += SkillDiffLine(DiffLineKind.Hunk, s"@@ -$oldStart,$oldCount +$newStart,$newCount @@")
      hunk.foreach: (op, line) =>
        val kind = op match
          case '=' => DiffLineKind.Context
          case '-' => DiffLineKind.Removed
          case '+' => DiffLineKind.Added
        out += SkillDiffLine(kind, line)
      oldLine += oldCount
      newLine += newCount
      cursor = until
    out.result()

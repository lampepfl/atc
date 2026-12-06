package atc

import atc.perms.Mode

/** Directive-driven, multi-file, mode-aware API reference (`ApiReference`). */
class ApiReferenceSuite extends munit.FunSuite:
  private val fullRef = ApiReference.full(Mode.Full)
  private val compactRef = ApiReference.compact(Mode.Full)

  test("all bundled lib files parse and cover every public Interface method"):
    assert(ApiReference.bundledSources.size >= 10, s"bundled files: ${ApiReference.bundledSources.map(_._1)}")
    assert(!fullRef.contains(ApiReference.Unavailable))

    val documentedTopLevel =
      for
        sec <- ApiReference.bundledCatalog.sections
        entry <- sec.entries
      yield entry.name

    val interfaceMethods = classOf[atc.lib.Interface].getMethods.toList
      .filter(_.getDeclaringClass.getName.startsWith("atc.lib."))
      .map(_.getName)
      .distinct
      .sorted
    assert(interfaceMethods.size > 40, interfaceMethods.size)
    assertEquals(interfaceMethods.filterNot(documentedTopLevel.toSet), Nil)

  test("compact reference collapses overloads with defaults, drops internal noise, and is much smaller"):
    for noise <- List("@assumeSafe", "import ", "package ", "this match", "private[atc]", "trait Cap", "JsonCodec") do
      assert(!compactRef.contains(noise), s"unexpected noise in compact: $noise")
      assert(!fullRef.contains(noise), s"unexpected noise in full: $noise")

    // Overloads are collapsed into single display signatures showing default parameters.
    assertEquals(compactRef.linesIterator.count(_.trim.startsWith("def exec(")), 1, compactRef)
    assert(
      compactRef.contains(
        "def exec(command: String, args: Seq[String] = Nil, options: ExecOptions = ExecOptions())(using Exec^, FileSystem^): ProcessResult"
      ),
      compactRef,
    )
    assertEquals(compactRef.linesIterator.count(_.trim.startsWith("def ask(")), 1, compactRef)
    assert(compactRef.contains("def searchSkill(query: String = \"\"): List[Skill]"), compactRef)
    assert(compactRef.contains("case class ProcessResult(exitCode: Int, stdout: String, stderr: String)\n"))
    assert(compactRef.contains("  def zip[B](that: Classified[B]): Classified[(T, B)]\n"))

    // Compact omits full-only code examples (`{{{`) and is substantially smaller than full.
    assert(!compactRef.contains("{{{"), "compact mode should omit full-only code examples")
    assert(fullRef.contains("{{{"), "full mode retains code examples")
    assert(compactRef.length * 10 < fullRef.length * 7, s"${compactRef.length} of ${fullRef.length}")

  test("short vs full descriptions mark entries that have fuller docs in help"):
    // `read` has only @short -> no ellipsis cut marker.
    assert(compactRef.contains("/** Read a whole file. */"), compactRef)
    // `sed` and `spawn` have both @short and @full -> marked with `…` in compact, expanded in full.
    assert(
      compactRef.contains("/** Replace regex matches in place and return match count (throws if 0 matches). … */"),
      compactRef,
    )
    assert(
      compactRef.contains("/** Start an interactive `Process` using `exec`'s grammar and checks. … */"),
      compactRef
    )
    assert(!fullRef.contains(" … */"), "full mode never truncates descriptions")

  test("mode filtering hides unavailable sections, types, tools, and mutating FileEntry members"):
    val ro = ApiReference.compact(Mode.ReadOnly)
    val local = ApiReference.compact(Mode.Local)

    // Read-only keeps read/search/classified/monitors/user/JSON tools and FileEntry/MemoryEntry read members.
    for present <-
        List(
          "def read(",
          "def cat(",
          "def grepRecursive(",
          "class FileEntry",
          "def readClassified(",
          "class Memory",
          "class MemoryEntry",
          "def recall(",
          "def recallClassified(",
          "def requestMemory[",
          "enum Json:",
        )
    do
      assert(ro.contains(present), s"missing in read-only: $present")

    // Read-only omits write tools, FileEntry/MemoryEntry update methods, commands/processes, and network.
    for hidden <- List(
        "File writing and editing",
        "Writing persistent memory",
        "Commands and processes",
        "─── Network",
        "def write(",
        "def remember(",
        "def rememberClassified(",
        "def forget(",
        "def replaceExact(",
        "def sed(",
        "def createSkill(",
        "update def write(",
        "update def writeClassified(",
        "update def delete(",
        "update def mkdir(",
        "class Exec",
        "class Process",
        "def exec(",
        "def spawn(",
        "class Network",
        "def httpGet(",
        "def httpPost(",
      )
    do assert(!ro.contains(hidden), s"unexpected in read-only: $hidden")

    // Local mode includes writes, memory writes, and commands, while still omitting network.
    for present <- List(
        "def write(",
        "def remember(",
        "def rememberClassified(",
        "def forget(",
        "def replaceExact(",
        "update def write(",
        "def exec(",
        "abstract class Process extends caps.ExclusiveCapability:",
      )
    do assert(local.contains(present), s"missing in local: $present")
    for hidden <- List("─── Network", "class Network", "case class HttpResponse", "def httpGet(", "def httpPost(") do
      assert(!local.contains(hidden), s"unexpected in local: $hidden")

  test("help returns full docs, coalesces multi-part types, and labels shared member names by mode"):
    val sed = ApiReference.help(Mode.Full, "sed")
    assert(sed.contains("It throws `IllegalArgumentException` when"), sed)
    assert(sed.contains("quoteReplacement(\"foo(a, b, c)\")"), sed)

    // `read` in Full mode shows top-level `read`, `FileEntry.read`, `MemoryEntry.read`, and `Process.read`;
    // in ReadOnly mode `Process.read` is excluded so only active-mode declarations appear.
    val readFull = ApiReference.help(Mode.Full, "read")
    for label <- List("// read", "// FileEntry.read", "// MemoryEntry.read", "// Process.read") do
      assert(readFull.contains(label), readFull)

    val readRo = ApiReference.help(Mode.ReadOnly, "read")
    assert(
      readRo.contains("// read") && readRo.contains("// FileEntry.read") && readRo.contains("// MemoryEntry.read"),
      readRo
    )
    assert(!readRo.contains("Process.read"), readRo)

    assertEquals(
      ApiReference.help(Mode.Full, "Process.read"),
      "/** Stdout produced since the last read, consumed; \"\" when there is none. Never blocks. */\ndef read(): String",
    )

    // `Json` coalesces both `enum Json` and `object Json` with member docs.
    val json = ApiReference.help(Mode.Full, "Json")
    assert(json.contains("enum Json:") && json.contains("object Json:") && json.contains("def parse("), json)

    // `FileEntry` in ReadOnly mode omits mutating `update def` members; Full mode includes them.
    assert(!ApiReference.help(Mode.ReadOnly, "FileEntry").contains("update def write("))
    assert(ApiReference.help(Mode.Full, "FileEntry").contains("update def write("))

  test("help notes the required mode when querying an out-of-mode tool, and suggests similar names"):
    val execInRo = ApiReference.help(Mode.ReadOnly, "exec")
    assert(execInRo.startsWith("// Unavailable in read-only mode (requires local or full mode)."), execInRo)
    assert(execInRo.contains("def exec("), execInRo)

    val httpInLocal = ApiReference.help(Mode.Local, "httpGet")
    assert(httpInLocal.startsWith("// Unavailable in local mode (requires full mode)."), httpInLocal)
    assert(httpInLocal.contains("def httpGet("), httpInLocal)

    val entryWriteInRo = ApiReference.help(Mode.ReadOnly, "FileEntry.write")
    assert(entryWriteInRo.startsWith("// Unavailable in read-only mode (requires local or full mode)."), entryWriteInRo)

    assertEquals(ApiReference.help(Mode.Full, "grepp"), "No API name `grepp`; similar names: grep.")
    assertEquals(ApiReference.help(Mode.Full, "nothing"), "No API name `nothing`.")

  test(
    "parser relies solely on special comments, supports @order/@modes/@code/@show, and rejects bad directives"
  ):
    val fileB =
      """// @order 20
        |// @section Second
        |// @modes full
        |trait IgnoredScalaTrait:
        |  def unannotatedHelper(x: Int): Int = x + 1
        |
        |  // @api customSig
        |  // @short Short summary.
        |  // @full Full details line 1.
        |  //   Full details line 2.
        |  // @code CUSTOM SIGNATURE(a = 1)
        |  def realCodeIsIgnored(): Unit = ()
        |""".stripMargin

    val fileA =
      """// @order 10
        |// @section First
        |// @short Intro line.
        |// @api Box
        |// @code TYPE Box
        |class UnparsedScalaSyntax
        |
        |// @api Box.item
        |// @show
        |  RAW MEMBER LINE
        |// @end
        |""".stripMargin

    val catalog = ApiReference.parse(Seq("b.scala" -> fileB, "a.scala" -> fileA))

    // File ordering puts `First` (@order 10) ahead of `Second` (@order 20), and ignores unannotated Scala defs.
    val fullOut = catalog.render(Mode.Full, compact = false)
    assert(fullOut.indexOf("First") < fullOut.indexOf("Second"), fullOut)
    assert(!fullOut.contains("IgnoredScalaTrait") && !fullOut.contains("unannotatedHelper"), fullOut)
    assert(!fullOut.contains("realCodeIsIgnored"), fullOut)
    assert(fullOut.contains("TYPE Box:\n  RAW MEMBER LINE"), fullOut)
    assert(fullOut.contains("CUSTOM SIGNATURE(a = 1)"), fullOut)

    val compactOut = catalog.render(Mode.Full, compact = true)
    assert(compactOut.contains("/** Short summary. … */"), compactOut)

    // `Second` (@modes full) vanishes in ReadOnly.
    val roOut = catalog.render(Mode.ReadOnly, compact = true)
    assert(roOut.contains("TYPE Box:\n  RAW MEMBER LINE") && !roOut.contains("Second"), roOut)

    // Validation catches unknown/removed directives, missing code specs, and unclosed @show blocks.
    intercept[IllegalArgumentException](ApiReference.parse(Seq("bad.scala" -> "// @api x\n// @bogus 1\n// @code x\n")))
    intercept[IllegalArgumentException](ApiReference.parse(Seq("bad.scala" ->
      "// @api x\n// @views full\n// @code x\n")))
    intercept[IllegalArgumentException](ApiReference.parse(Seq("bad.scala" -> "// @api x\n// @nocode\n")))
    intercept[IllegalArgumentException](ApiReference.parse(Seq("bad.scala" -> "// @api x\n// @short hi\ndef x = 1\n")))
    intercept[IllegalArgumentException](ApiReference.parse(Seq("bad.scala" -> "// @api x\n// @show\ndef x = 1\n")))
    intercept[IllegalArgumentException](
      ApiReference.parse(Seq("bad.scala" -> "// @api Missing.member\n// @code def member: Unit\n"))
    )

  test("ordinary // @foo comments inside @show..@end are captured verbatim and internal lib files are excluded"):
    val src =
      """// @section Demo
        |// @api sample
        |// @short Example entry.
        |// @show
        |  // @note ordinary comment inside shown code
        |  def sample(x: Int): Int = x
        |// @end
        |""".stripMargin
    val rendered = ApiReference.parse(Seq("demo.scala" -> src)).render(Mode.Full, compact = false)
    assert(rendered.contains("// @note ordinary comment inside shown code"), rendered)
    assert(rendered.contains("def sample(x: Int): Int = x"), rendered)

    val bundledNames = ApiReference.bundledSources.map(_._1)
    assert(!bundledNames.exists(_.endsWith("Runtime.scala")), bundledNames.toString)
    assert(!bundledNames.exists(_.endsWith("JsonCodec.scala")), bundledNames.toString)

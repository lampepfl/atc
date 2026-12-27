package atc.agent

import atc.TextFiles
import atc.perms.Decision
import atc.sandbox.ExecutionResult

/** Renders one sandbox evaluation as the text returned to the model. */
object ToolOutput:
  /** A hint appended to tool output for a common capture-checking or safe-mode error. */
  private final case class Hint(applies: String => Boolean, text: String)
  private val hints = List(
    Hint(
      _.contains("needs an explicit type because the inferred type does not conform"),
      "top-level vals that hold capabilities (FileEntry, Process, closures using println/fs) need an explicit type, e.g. `val p: Process^{ex} = spawn(...)` or `val e: FileEntry^{fs} = access(...)`, or use a `def` / inline expression."
    ),
    Hint(
      out => out.contains("Mutable variable") && out.contains("does not extend") && out.contains("Stateful"),
      "safe mode rejects top-level `var`s; put the `var` inside a `def` or a lambda, or a block that is not the whole snippet (`val total = { var n = 0; ...; n }`), and return the immutable result."
    ),
    Hint(
      out =>
        (out.contains("Cannot refer to") && out.contains("from safe code")) ||
          out.contains("[mutable-collection]") || out.contains("[mutable-builder]") ||
          out.contains("[mutable-state]") || out.contains("[sandbox-disallowed]"),
      "that API is not available in safe mode (only the sandbox API, immutable collections and plain JDK utilities are); e.g. `throw RuntimeException(...)` instead of sys.error, and a local `var` over an immutable `List`/`Vector`/`Map` instead of `ListBuffer`/`mutable.Map`."
    ),
    Hint(
      _.contains("Cannot run program"),
      "the program could not be started. Check PATH, the executable and interpreter, permissions and working directory. exec runs no shell: `exec(\"git status\")` is split into words for you, pipes and `<`/`>`/`>>`/`2>&1` work, but `&&`, `;`, globs and `$VAR` do not; run steps one by one and combine in Scala.",
    ),
    Hint(
      _.contains("NotDirectoryException"),
      "that path is a file, not a directory: use `cat`/`read` on it, or `ls`/`walk`/`find` on its parent."
    ),
    Hint(
      out =>
        out.contains("Ambiguous given instances") &&
          List("FileSystem", "Memory", "Exec", "Network", "IOCap").exists(out.contains),
      "do not define your own capability givens; use `requestFiles`/`requestMemory`/`requestExec`/`requestNetwork` blocks."
    ),
    Hint(
      out => out.contains("cannot subsume a read-only capture set") || out.contains("Cannot call update method"),
      "you only have read-only access there: a bare `FileSystem`/`Memory`/`IOCap` type is the read-only view (write `FileSystem^` / `Memory^` / `IOCap^` for the full one in your own signatures), and in read-only sandbox mode nothing can write, run commands or use the network. Say so and let the user switch modes (/mode) instead of working around it."
    ),
    Hint(
      out => List("Network", "Exec").exists(name => out.contains(s"No given instance of type atc.lib.$name")),
      "that capability does not exist in the current sandbox mode (local: no network; read-only: no commands, no network); tell the user which mode the task needs (/mode local, /mode full)."
    ),
  )

  /** The result as the model sees it: the rendered output with a hint for common
    * errors, cut in the middle beyond `maxChars` so both the first diagnostics and
    * the tail survive. After the cut come a hint keyed on the snippet `code` itself
    * ([[codeHint]]), since it concerns what the snippet wrote rather than what it
    * printed, and a note for every decision the user made at a permission prompt
    * during the run. The model cannot see the prompts and the system prompt never
    * changes with a grant, so this note is how it learns whether a grant was for
    * this call or for the session. */
  def renderForModel(
    result: ExecutionResult,
    maxChars: Int,
    decisions: List[(Decision, String)] = Nil,
    code: String = "",
  ): String =
    val base = result.render
    // Hints key on diagnostics, which only a failed run carries. A successful run's
    // output is data the model asked for, and a file that quotes a compiler message
    // (this project's own docs do) must not earn the hint for that message.
    val diagHint = if result.success then None else hints.find(_.applies(base)).map(_.text)
    val bounded =
      if base.length <= maxChars then base
      else
        val tailMax = maxChars / 3
        val headMax = maxChars - tailMax
        val head = TextFiles.takeChars(base, headMax)
        val tail = TextFiles.takeRightChars(base, tailMax)
        s"$head\n... [${base.length - head.length - tail.length} characters omitted] ...\n$tail"
    val trailingHints = diagHint.toList ++ codeHint(code).toList
    val trailingDecision = Option.when(decisions.nonEmpty)(decisionNote(decisions))
    val metadata = trailingHints.map(h => s"Hint: $h") ++ trailingDecision.toList
    if metadata.isEmpty then bounded
    else
      // Frame untrusted execution output inside a dynamic backtick fence whenever host-authored
      // hints or `[permissions: ...]` notes follow, so program output cannot forge them.
      val fence = AgentMessages.fenceFor(bounded)
      s"$fence\n$bounded\n$fence\n${metadata.mkString("\n")}"

  /** Warn when an escaped quote would be written literally from a plain triple-quoted string. */
  private def codeHint(code: String): Option[String] =
    Option.when(hasEscapedQuoteInRawLiteral(code))(
      "inside a plain triple-quoted literal `\\\"` is two characters, a backslash and a quote, so the text " +
        "you wrote contains backslashes; send such text in the call's `texts` argument instead and read it " +
        "with `texts(\"name\")`, which keeps it exactly as sent."
    )

  /** Whether `code` has a triple-quoted literal without an interpolator prefix whose body
    * contains `\"`. Skips line/block comments and ordinary string literals so `"""` in a
    * comment or normal string does not trigger a false positive. */
  private[atc] def hasEscapedQuoteInRawLiteral(code: String): Boolean =
    val quotes = "\"\"\""
    val n = code.length
    var i = 0
    var found = false
    while !found && i < n do
      val c = code.charAt(i)
      if c == '/' && i + 1 < n && code.charAt(i + 1) == '/' then
        val nl = code.indexOf('\n', i + 2)
        i = if nl < 0 then n else nl + 1
      else if c == '/' && i + 1 < n && code.charAt(i + 1) == '*' then
        var depth = 1
        i += 2
        while i < n && depth > 0 do
          if code.charAt(i) == '/' && i + 1 < n && code.charAt(i + 1) == '*' then
            depth += 1
            i += 2
          else if code.charAt(i) == '*' && i + 1 < n && code.charAt(i + 1) == '/' then
            depth -= 1
            i += 2
          else i += 1
      else if code.startsWith(quotes, i) then
        val prefixed = i > 0 && (Character.isLetterOrDigit(code.charAt(i - 1)) || code.charAt(i - 1) == '_')
        val end = code.indexOf(quotes, i + 3)
        val stop = if end < 0 then n else end
        if !prefixed && code.substring(i + 3, stop).contains("\\\"") then found = true
        if end < 0 then i = n
        else
          var after = end + 3
          while after < n && code.charAt(after) == '"' do after += 1
          i = after
      else if c == '"' then
        i += 1
        while i < n && code.charAt(i) != '"' && code.charAt(i) != '\n' && code.charAt(i) != '\r' do
          if code.charAt(i) == '\\' && i + 1 < n then i += 2 else i += 1
        if i < n && code.charAt(i) == '"' then i += 1
      else i += 1
    found

  private val DecisionWhitespace = "[\\r\\n\\t]+".r

  /** What the user decided at the prompts of one call, for the model:
    * `[permissions: the user allowed commands npm * once (this call only; a
    * later call must ask again); the user allowed read on '/x' for the rest of
    * this session (no request needed from now on)]`. */
  private def decisionNote(decisions: List[(Decision, String)]): String =
    def singleLine(s: String): String = DecisionWhitespace.replaceAllIn(s, " ").trim
    val parts = decisions.map:
      case (Decision.AllowOnce, what) =>
        s"the user allowed ${singleLine(what)} once (this call only; a later call must ask again)"
      case (Decision.AllowSession, what) =>
        s"the user allowed ${singleLine(what)} for the rest of this session (no request needed from now on)"
      case (Decision.AllowAlways, what) =>
        s"the user allowed ${singleLine(what)} and saved it to the project config (no request needed from now on, nor in later sessions)"
      case (Decision.Deny, what) =>
        s"the user denied ${singleLine(what)} (this request was not approved; do not repeat it unchanged or infer a permanent ban on every item)"
      case (Decision.Revise(instructions), what) =>
        s"the user requested changes to ${singleLine(what)} (no permission granted). User instructions: ${ujson.write(instructions)}. " +
          "Revise the plan to follow these instructions and request only the permissions still needed; this is not a blanket denial"
      // Not the user's no: they are probably away, so the agent carries on without asking again.
      case (Decision.TimedOut, what) =>
        s"nobody answered the request for ${singleLine(what)} in time, so it was auto-rejected (the user did not decide " +
          "and is probably away). Do not repeat this request, and avoid other permission requests and `ask` " +
          "questions in this turn: a request would wait the full time again, and a question until the user " +
          "returns. Continue the task with an approach that works within the permissions you already have; if it " +
          "truly cannot be finished without this permission, do everything else you can and say at the end which " +
          "permission you need and why"
    s"[permissions: ${parts.mkString("; ")}]"

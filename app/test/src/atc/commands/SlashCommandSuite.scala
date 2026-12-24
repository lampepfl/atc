package atc.commands

import atc.skills.Skill

/** The slash-command table: what `/help` prints, what Tab offers, and how a
  * typed line resolves (names, aliases, arguments). */
class SlashCommandSuite extends munit.FunSuite:
  import SlashCommand.*

  test("every name and alias is unique, and names are offered for completion in help order"):
    val spellings = values.toList.flatMap(c => c.name :: c.aliases.toList)
    assertEquals(spellings.distinct, spellings)
    assertEquals(names.head, "/help")
    assertEquals(names.last, "/quit")
    assert(names.forall(_.startsWith("/")))

  test("an alias that starts a name or another alias belongs to that command (Enter runs the selected row)"):
    for command <- values; alias <- command.aliases; other <- values do
      if other.name.startsWith(alias) then assertEquals(other, command, alias)
      for otherAlias <- other.aliases if otherAlias.startsWith(alias) do assertEquals(other, command, alias)

  test("parse resolves names and aliases case-insensitively and splits off the argument"):
    assertEquals(parse("/compact preserve paths"), Right((Compact, "preserve paths")))
    assertEquals(parse("/help"), Right((Help, "")))
    assertEquals(parse("/?"), Right((Help, "")))
    assertEquals(parse("/Q"), Right((Quit, "")))
    assertEquals(parse("  /model   gpt-5  "), Right((Model, "gpt-5")))
    assertEquals(parse("/classified off"), Right((ClassifiedModel, "off")))
    assertEquals(parse("/mode read only"), Right((Mode, "read only")))
    assertEquals(parse("/title review of #24"), Right((Title, "review of #24")))
    // Code keeps its case and its newlines (a pasted block).
    assertEquals(parse("/run val X = 1\nX + 1"), Right((Run, "val X = 1\nX + 1")))
    assertEquals(parse("/scala"), Right((Run, "")))

  test("a line starting with an absolute path is a request; a mistyped command is still a command"):
    assert(!isCommandLine("/Users/me/project/Main.scala fails to compile, fix it"))
    assert(!isCommandLine("  /etc/hosts"))
    assert(isCommandLine("/hlep"))
    assert(isCommandLine(" /model gpt-5"))
    assert(isCommandLine("/save ~/notes/session.json"))
    assert(isCommandLine("/run val ratio = a / b"))
    assert(!isCommandLine("fix /tmp/x"))

  test("a command's arguments complete under its aliases and in any case"):
    val source = Commands.CompletionSource(
      labels = () => List("a", "p/b"),
      efforts = () => List("low", "high"),
      classifiedLabels = () => List("a", "p/b"),
      providerNames = () => List("open", "fixed"),
    )
    def complete(words: String*) = Commands.complete(words.toList, source)
    assertEquals(complete("/mo"), names)
    assert(complete("/ex").contains("/exit"))
    assert(complete("/ap").contains("/api"))
    assertEquals(complete("/classified", ""), List("none", "a", "p/b"))
    assertEquals(complete("/MODEL", "p"), List("a", "p/b"))
    assertEquals(complete("/providers", ""), List("refresh"))
    assertEquals(complete("/providers", "REFRESH", ""), List("open", "fixed"))
    assertEquals(complete("/effort", ""), List("low", "high"))
    assertEquals(complete("/permissions", ""), List("grant", "revoke"))
    assertEquals(complete("/config", "notifications", ""), List("auto", "system", "terminal", "bell", "off"))
    assertEquals(complete("/config", "startup", ""), List("resume", "fresh", "ask"))
    assertEquals(complete("/config", "startup", "fresh", ""), List("global", "project"))
    assertEquals(complete("/model", "a", ""), Nil)
    assertEquals(complete("/bogus", ""), Nil)

  test("parse reports an unknown command by what was typed"):
    assertEquals(parse("/bogus 1 2"), Left("/bogus"))
    assertEquals(parse("/helpme"), Left("/helpme"))

  test("helpSections groups every command with aliases and appends skills"):
    val skills = List(Skill("review", "Review diff", "check $ARGUMENTS", Skill.Source.Project))
    val sections = SlashCommand.helpSections(skills)
    assertEquals(sections.last._1, "Skills")
    assertEquals(sections.last._2, List("/review [args]" -> "Review diff (project)"))
    val builtInRows = sections.dropRight(1).flatMap(_._2)
    assertEquals(builtInRows.size, SlashCommand.values.length)
    assert(builtInRows.exists(_._1 == "/quit (/exit, /q)"), builtInRows.toString)
    assert(builtInRows.exists(_._1 == "/help (/h, /?)"), builtInRows.toString)

  test("rich completions offer skills, grant indices, process/monitor IDs, and output IDs"):
    val source = Commands.CompletionSource(
      labels = () => List("gpt"),
      efforts = () => List("high"),
      classifiedLabels = () => List("local"),
      scopes = () => List("session"),
      skillNames = () => List("/review"),
      grantTargets = () => List("all", "1", "2"),
      rejectedTargets = () => List("all", "1"),
      processIds = () => List("all", "p1"),
      monitorIds = () => List("all", "m2"),
      outputIds = () => List("last", "3", "2"),
    )
    def complete(words: String*) = Commands.complete(words.toList, source)
    assert(complete("/rev").contains("/review"))
    assertEquals(complete("/auto", ""), List("on", "off"))
    assertEquals(complete("/perms", "grant", ""), List("all", "1"))
    assertEquals(complete("/perms", "revoke", ""), List("all", "1", "2"))
    assertEquals(complete("/permissions", "REVOKE", "1"), List("all", "1", "2"))
    assertEquals(complete("/kill", ""), List("all", "p1"))
    assertEquals(complete("/monitors", "stop", ""), List("all", "m2"))
    assertEquals(complete("/output", ""), List("last", "3", "2"))

  test("/skills parses and completes subcommands and skill targets"):
    assertEquals(parse("/skills"), Right((Skills, "")))
    assertEquals(parse("/skills disable review"), Right((Skills, "disable review")))
    val source = Commands.CompletionSource(
      skillTargets =
        case "enable" => List("off-skill")
        case "disable" => List("on-skill")
        case "delete" => List("off-skill", "on-skill")
        case _ => Nil
    )
    def complete(words: String*) = Commands.complete(words.toList, source)
    assertEquals(complete("/skills", ""), List("list", "enable", "disable", "delete"))
    assertEquals(complete("/skills", "enable", ""), List("off-skill"))
    assertEquals(complete("/skills", "disable", ""), List("on-skill"))
    assertEquals(complete("/skills", "delete", ""), List("off-skill", "on-skill"))
    assertEquals(complete("/skills", "list", ""), Nil)

  test("SessionCommands.formatEntry formats picker rows for current and other directories"):
    val now = java.time.Instant.parse("2026-12-01T12:00:00Z").nn
    val summary = atc.agent.SessionStore.Summary(
      path = java.nio.file.Path.of("a.json").nn,
      savedAt = now.minusSeconds(120).nn,
      cwd = Some("~/work/atc"),
      model = "openai/gpt-5",
      messages = 6,
      goal = "Polish UX and add JSON output",
      lastRequest = "",
    )
    assertEquals(
      SessionCommands.formatEntry(summary, isCurrentDirectory = true, now = now),
      "[this directory] 2m ago · 6 msgs · openai/gpt-5 · Polish UX and add JSON output",
    )
    assertEquals(
      SessionCommands.formatEntry(summary, isCurrentDirectory = false, now = now),
      "[atc] 2m ago · 6 msgs · openai/gpt-5 · Polish UX and add JSON output",
    )

  test("/image and /attach parse and complete subcommands and staged image targets"):
    assertEquals(parse("/image"), Right((Image, "")))
    assertEquals(parse("/attach shot.png"), Right((Image, "shot.png")))
    assertEquals(parse("/image paste"), Right((Image, "paste")))
    val source = Commands.CompletionSource(
      imageTargets = sub => if sub.equalsIgnoreCase("rm") then List("all", "1", "2") else Nil
    )
    def complete(words: String*) = Commands.complete(words.toList, source)
    assertEquals(complete("/image", ""), List("paste", "clear", "rm"))
    assertEquals(complete("/attach", ""), List("paste", "clear", "rm"))
    assertEquals(complete("/image", "rm", ""), List("all", "1", "2"))
    assertEquals(complete("/image", "clear", ""), Nil)

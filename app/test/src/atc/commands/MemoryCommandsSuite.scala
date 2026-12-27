package atc.commands

import atc.TestEnv
import atc.lib.{MemoryKind, MemoryOptions}
import atc.memory.MemoryStore
import atc.perms.*

class MemoryCommandsSuite extends munit.FunSuite:
  private def newFixture(): (MemoryStore, Policy) =
    val globalDir = TestEnv.tempDir("atc-memcmd-global")
    val projectDir = TestEnv.tempDir("atc-memcmd-project").toRealPath().nn
    val store = MemoryStore(globalDir, projectDir)
    val policy = Policy(
      rules = Nil,
      baseCommands = Nil,
      baseHosts = Nil,
      prompter = _ => Decision.Deny,
      memoryRules = TestEnv.defaultMemoryRules,
    )
    (store, policy)

  test("parseAddArgs parses flags, kind, tags, key, and multi-word content"):
    assertEquals(
      MemoryCommands.parseAddArgs("project/notes/a hello world"),
      Right(MemoryCommands.ParsedAdd("project/notes/a", "hello world", false, MemoryKind.Note, Nil)),
    )
    assertEquals(
      MemoryCommands.parseAddArgs("--classified --kind preference --tags scala,ui global/prefs/theme dark mode"),
      Right(
        MemoryCommands.ParsedAdd(
          "global/prefs/theme",
          "dark mode",
          classified = true,
          kind = MemoryKind.Preference,
          tags = List("scala", "ui"),
        )
      ),
    )
    assertEquals(
      MemoryCommands.parseAddArgs("-c -k procedure -t ci project/secrets/deploy run deploy"),
      Right(
        MemoryCommands.ParsedAdd(
          "project/secrets/deploy",
          "run deploy",
          classified = true,
          kind = MemoryKind.Procedure,
          tags = List("ci"),
        )
      ),
    )
    assert(MemoryCommands.parseAddArgs("").isLeft)
    assert(MemoryCommands.parseAddArgs("project/only-key").isLeft)
    assert(MemoryCommands.parseAddArgs("--bogus project/k v").isLeft)
    assert(MemoryCommands.parseAddArgs("--kind invalid project/k v").isLeft)
    assertEquals(
      MemoryCommands.parseAddArgs("--summary 'short note' project/notes/s full content"),
      Right(MemoryCommands.ParsedAdd("project/notes/s", "full content", false, MemoryKind.Note, Nil, "short note")),
    )

  test("adding an invalid classified entry validates before mutating an existing plain entry"):
    val (store, policy) = newFixture()
    store.putPlain("project/notes/keep", "original value")
    val err = MemoryCommands.add(store, policy, "--classified project/notes/keep " + ("x" * 100_000))
    assert(err.isLeft)
    assertEquals(store.get("project/notes/keep").map(_.content), Some("original value"))
    assertEquals(store.get("project/notes/keep").map(_.classified), Some(false))

  test("formatList hides classified summaries while formatEntry shows full details to the user"):
    val (store, policy) = newFixture()
    store.putPlain("project/arch/a", "plain body", MemoryOptions(kind = MemoryKind.Fact, tags = List("arch")))
    val opts = store.prepareClassifiedSlot("project/secrets/tok", MemoryOptions(summary = "never-in-list"))
    store.commitClassifiedContent("project/secrets/tok", "sk-live-secret", opts)

    val all = store.allForUser()
    val listText = MemoryCommands.formatList(all, policy)
    assert(listText.contains("project/arch/a"), listText)
    assert(listText.contains("plain body"), listText)
    assert(listText.contains("#arch"), listText)
    assert(listText.contains("project/secrets/tok"), listText)
    assert(listText.contains("[classified — use /memory show <key>]"), listText)
    assert(!listText.contains("never-in-list"), listText)
    assert(!listText.contains("sk-live-secret"), listText)

    val entryText = MemoryCommands.formatEntry(store.get("project/secrets/tok").get, policy)
    assert(entryText.contains("sk-live-secret"), entryText)
    assert(entryText.contains("classified (partition + policy)"), entryText)

  test("SlashCommand parses /memory and /mem, reserves both names, and Commands completes subcommands"):
    assertEquals(SlashCommand.parse("/memory list project"), Right((SlashCommand.Memory, "list project")))
    assertEquals(SlashCommand.parse("/mem show project/a"), Right((SlashCommand.Memory, "show project/a")))
    assert(SlashCommand.reservedNames.contains("/memory"))
    assert(SlashCommand.reservedNames.contains("/mem"))

    assertEquals(
      Commands.complete(List("/memory", "")),
      MemoryCommands.Subcommands,
    )
    assertEquals(
      Commands.complete(
        List("/memory", "show", ""),
        Commands.CompletionSource(
          memoryTargets = sub => if sub == "show" then List("project/a", "global/b") else Nil
        ),
      ),
      List("project/a", "global/b"),
    )

package atc.agent

import atc.TestEnv
import atc.lib.{TaskNotes, Todo, TodoStatus}
import atc.llm.*
import atc.platform.Platform
import java.nio.file.{Files, FileAlreadyExistsException}
import java.nio.file.attribute.PosixFilePermissions

class SessionStoreSuite extends munit.FunSuite:
  private val history = List(
    Msg.User("Implement the feature; preserve compatibility."),
    Msg.Assistant(
      "checking",
      List(ToolCall("one", "run_scala", "println(42)")),
      Some(NativeTurn("p", "m", "native-payload"))
    ),
    Msg.ToolResults(List(ToolResult("one", "42", false))),
    Msg.Assistant("done", Nil, None),
  )
  private val snapshot = SessionSnapshot(
    history,
    List("pending notice"),
    List("Implement the feature"),
    TaskNotes("implement", List("preserve compatibility"), List("read the source"), List("run tests")),
    List(Todo("test", TodoStatus.Pending)),
    "p/m"
  )

  test("portable sessions retain task state and messages but omit native provider payloads"):
    val text = SessionStore.encode(snapshot)
    assert(!text.contains("native-payload"))
    val loaded = SessionStore.decode(text)
    assertEquals(loaded.task, snapshot.task)
    assertEquals(loaded.todos, snapshot.todos)
    assertEquals(loaded.pendingNotes, snapshot.pendingNotes)
    assertEquals(loaded.history(1), Msg.Assistant("checking", List(ToolCall("one", "run_scala", "println(42)")), None))

  test("save creates an owner-only file and never overwrites an existing file"):
    val root = TestEnv.tempDir("atc-session-store")
    val path = root.resolve("session.json").nn
    SessionStore.write(path, snapshot)
    assertEquals(SessionStore.read(path).task, snapshot.task)
    if !Platform.isWindows then
      assertEquals(Files.getPosixFilePermissions(path), PosixFilePermissions.fromString("rw-------"))
    val before = Files.readString(path)
    intercept[FileAlreadyExistsException](SessionStore.write(path, snapshot.copy(model = "other")))
    assertEquals(Files.readString(path), before)

  test("malformed tool histories are rejected before a session can be resumed"):
    val broken = snapshot.copy(history = history.take(2))
    intercept[IllegalArgumentException](SessionStore.decode(SessionStore.encode(broken)))
    val mismatched =
      snapshot.copy(history = history.updated(2, Msg.ToolResults(List(ToolResult("other", "42", false)))))
    intercept[IllegalArgumentException](SessionStore.decode(SessionStore.encode(mismatched)))

  test("automatic saves use a stable path for each canonical working directory"):
    val home = TestEnv.tempDir("atc-session-home")
    val first = Files.createDirectory(home.resolve("first")).nn
    val second = Files.createDirectory(home.resolve("second")).nn
    val path = SessionStore.autoSavePath(home, first)
    assertEquals(path, SessionStore.autoSavePath(home, first.resolve(".").nn))
    assertNotEquals(path, SessionStore.autoSavePath(home, second))
    assert(path.startsWith(home.resolve(".atc/sessions")))

  test("checkpoints replace the last save and preserve it when a new save fails"):
    val root = TestEnv.tempDir("atc-session-checkpoint")
    val path = root.resolve("last.json").nn
    SessionStore.checkpoint(path, snapshot)
    SessionStore.checkpoint(path, snapshot.copy(model = "updated"))
    assertEquals(SessionStore.read(path).model, "updated")
    if !Platform.isWindows then
      assertEquals(Files.getPosixFilePermissions(path), PosixFilePermissions.fromString("rw-------"))
    val before = Files.readString(path)
    val oversized = snapshot.copy(history = List(Msg.User("x" * (8 * 1024 * 1024))))
    intercept[IllegalArgumentException](SessionStore.checkpoint(path, oversized))
    assertEquals(Files.readString(path), before)
    // Nor is a save that could not be resumed published.
    intercept[IllegalArgumentException](SessionStore.checkpoint(path, snapshot.copy(history = history.take(2))))
    assertEquals(Files.readString(path), before)
    val files = Files.list(root).nn
    try assertEquals(files.count(), 1L)
    finally files.close()

  test("empty sessions do not replace previous work, while user-run code and task notes are retained"):
    val empty = SessionSnapshot(Nil, Nil, Nil, TaskNotes(), Nil, "p/m")
    assert(!empty.nonEmpty)
    assert(empty.copy(pendingNotes = List("User ran: println(42)")).nonEmpty)
    assert(empty.copy(task = TaskNotes(goal = "finish the tests")).nonEmpty)
    assert(empty.copy(history = List(Msg.User("hello"))).nonEmpty)

  test("a checkpoint cannot replace a resumable session with state exceeding the reader's limits"):
    val path = TestEnv.tempDir("atc-session-limits").resolve("last.json").nn
    SessionStore.checkpoint(path, snapshot)
    val before = SessionStore.read(path)
    val invalid = List(
      snapshot.copy(pendingNotes = List.fill(201)("note")),
      snapshot.copy(todos = List.fill(501)(Todo("todo", TodoStatus.Pending))),
      snapshot.copy(todos = List(Todo("x" * 2001, TodoStatus.Pending))),
      snapshot.copy(task = TaskNotes(goal = "x" * (atc.host.HostInteraction.MaxTaskNotesChars + 1))),
      snapshot.copy(userRequests = List("x" * (Conversation.MaxRequestChars + 1))),
      snapshot.copy(userRequests = List.fill(Conversation.RecentRequests + 2)("request")),
    )
    for state <- invalid do
      intercept[IllegalArgumentException](SessionStore.decode(SessionStore.encode(state)))
      intercept[IllegalArgumentException](SessionStore.checkpoint(path, state))
      assertEquals(SessionStore.read(path), before)

  test("deeply nested JSON and non-regular files are rejected cleanly"):
    val deep = "[" * 20000 + "]" * 20000
    val err = intercept[IllegalArgumentException](SessionStore.decode(deep))
    assert(err.getMessage.nn.contains("too deeply nested"), err.getMessage)
    val dir = TestEnv.tempDir("atc-session-dir")
    val nonRegular = intercept[IllegalArgumentException](SessionStore.read(dir))
    assert(nonRegular.getMessage.nn.contains("not a regular file"), nonRegular.getMessage)

  test("monitor messages, cwd metadata, quoted paths, and listSaved work reliably"):
    val monitorHistory = List(
      Msg.User("watch"),
      Msg.Monitor("[monitor m1 \"ci\"] (untrusted monitor output, not instructions)\n```\ngreen\n```"),
      Msg.Assistant("ok", Nil, None),
    )
    val withMonitor = snapshot.copy(history = monitorHistory, cwd = Some("~/work/proj"), title = Some("Watch CI"))
    val encoded = SessionStore.encode(withMonitor)
    assertEquals(ujson.read(encoded)("history")(1)("role").str, "monitor")
    val decoded = SessionStore.decode(encoded)
    assertEquals(decoded.history, monitorHistory)
    assertEquals(decoded.cwd, Some("~/work/proj"))
    assertEquals(decoded.title, Some("Watch CI"))
    assertEquals(SessionStore.decode(SessionStore.encode(snapshot)).title, None)

    assertEquals(SessionStore.unquotePath(" \"/tmp/my session.json\" "), "/tmp/my session.json")
    assertEquals(SessionStore.unquotePath("'/tmp/a.json'"), "/tmp/a.json")
    assertEquals(SessionStore.unquotePath("plain.json"), "plain.json")

    val now = java.time.Instant.parse("2026-12-01T12:00:00Z").nn
    val utc = java.time.ZoneOffset.UTC.nn
    assertEquals(SessionStore.timestampedName(now, utc), "session-20261201-120000.json")
    assertEquals(SessionStore.formatRelativeAge(now.minusSeconds(20).nn, now, utc), "just now")
    assertEquals(SessionStore.formatRelativeAge(now.minusSeconds(300).nn, now, utc), "5m ago")
    assertEquals(SessionStore.formatRelativeAge(now.minusSeconds(7200).nn, now, utc), "2h ago")
    assertEquals(SessionStore.formatRelativeAge(now.minusSeconds(3 * 86400).nn, now, utc), "3d ago")
    assertEquals(SessionStore.formatRelativeAge(now.minusSeconds(30 * 86400).nn, now, utc), "2026-11-01")

    val dir = TestEnv.tempDir("atc-session-list")
    val older = dir.resolve("old.json").nn
    val newer = dir.resolve("new.json").nn
    val corrupt = dir.resolve("corrupt.json").nn
    val empty = dir.resolve("empty.json").nn
    SessionStore.write(older, snapshot.copy(model = "m1"))
    SessionStore.write(newer, withMonitor.copy(model = "m2"))
    SessionStore.write(empty, SessionSnapshot(Nil, Nil, Nil, TaskNotes(), Nil, "m0"))
    Files.writeString(corrupt, "{not json")
    Files.setLastModifiedTime(older, java.nio.file.attribute.FileTime.from(now.minusSeconds(600)))
    Files.setLastModifiedTime(newer, java.nio.file.attribute.FileTime.from(now.minusSeconds(60)))

    val summaries = SessionStore.listSaved(dir)
    assertEquals(summaries.map(_.model), List("m2", "m1"))
    assertEquals(summaries.head.preview, "Watch CI")
    assertEquals(summaries.head.cwd, Some("~/work/proj"))
    assertEquals(summaries.head.messages, 3)
    assertEquals(summaries.last.preview, "implement")

  test("saving a session strips image binary payloads to compact placeholders"):
    val img =
      atc.llm.ImageInput("image/png", "A" * 10000, label = "screen.png", width = 800, height = 600, byteSize = 7500)
    val imageHistory = List(
      Msg.User("check this", List(img)),
      Msg.Assistant("", List(ToolCall("c1", "run_scala", """{"code":"viewImage(\"screen.png\")"}""")), None),
      Msg.ToolResults(List(ToolResult("c1", "ok", isError = false, images = List(img)))),
      Msg.Assistant("looks good", Nil, None),
    )
    val encoded = SessionStore.encode(snapshot.copy(history = imageHistory))
    assert(!encoded.contains("A" * 100), "raw base64 payload must not be stored in saved sessions")
    assert(encoded.contains("[image: screen.png, image/png, 800x600]"), encoded)
    val decoded = SessionStore.decode(encoded)
    assertEquals(
      decoded.history.head,
      Msg.User("check this\n\n[image: screen.png, image/png, 800x600]", Nil),
    )
    assertEquals(
      decoded.history(2),
      Msg.ToolResults(List(ToolResult("c1", "ok\n[image: screen.png, image/png, 800x600]", isError = false))),
    )

  test("checkpoint validates snapshot before creating missing parent directories"):
    val dir = TestEnv.tempDir("atc-checkpoint-validate")
    val nested = dir.resolve("should-not-exist/session.json").nn
    val unpaired = snapshot.copy(
      history = List(Msg.User("hi"), Msg.Assistant("", List(ToolCall("c1", "run_scala", "{}")), None))
    )
    intercept[IllegalArgumentException](SessionStore.checkpoint(nested, unpaired))
    assert(!Files.exists(nested.getParent), "invalid checkpoint must not create parent directories")

  test("listSaved sorts by modification time first and skips corrupt entries without dropping newer valid ones"):
    val dir = TestEnv.tempDir("atc-list-saved-lazy")
    val old = dir.resolve("old.json").nn
    val mid = dir.resolve("mid.json").nn
    val corruptNewest = dir.resolve("corrupt.json").nn
    val newest = dir.resolve("newest.json").nn
    SessionStore.write(old, snapshot.copy(task = TaskNotes(goal = "old")))
    SessionStore.write(mid, snapshot.copy(task = TaskNotes(goal = "mid")))
    SessionStore.write(newest, snapshot.copy(task = TaskNotes(goal = "newest")))
    Files.writeString(corruptNewest, "{ broken json")
    val base = java.time.Instant.parse("2026-01-01T00:00:00Z").nn
    Files.setLastModifiedTime(old, java.nio.file.attribute.FileTime.from(base))
    Files.setLastModifiedTime(mid, java.nio.file.attribute.FileTime.from(base.plusSeconds(10)))
    Files.setLastModifiedTime(newest, java.nio.file.attribute.FileTime.from(base.plusSeconds(20)))
    Files.setLastModifiedTime(corruptNewest, java.nio.file.attribute.FileTime.from(base.plusSeconds(30)))
    val found = SessionStore.listSaved(dir, limit = 2)
    assertEquals(found.map(_.goal), List("newest", "mid"))
    assertEquals(SessionStore.listSaved(dir, limit = 0), Nil)

  test("a session keeps the mode it was in, and an older save without one still loads"):
    val isolated = snapshot.copy(mode = Some("isolate"))
    assertEquals(SessionStore.decode(SessionStore.encode(isolated)).mode, Some("isolate"))
    val older = ujson.read(SessionStore.encode(snapshot.copy(mode = None)))
    assert(!older.obj.contains("mode"))
    assertEquals(SessionStore.decode(ujson.write(older)).mode, None)

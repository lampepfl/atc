package atc.memory

import atc.TestEnv
import atc.lib.{MemoryKind, MemoryOptions}
import atc.perms.*
import atc.platform.Platform

import java.nio.file.Files
import java.nio.file.attribute.PosixFilePermission
import java.time.Instant
import scala.jdk.CollectionConverters.*

class MemoryStoreSuite extends munit.FunSuite:
  private def newStore(): (MemoryStore, java.nio.file.Path, java.nio.file.Path) =
    val globalDir = TestEnv.tempDir("atc-mem-global")
    val projectDir = TestEnv.tempDir("atc-mem-project").toRealPath().nn
    (MemoryStore(globalDir, projectDir), globalDir, projectDir)

  test("MemoryKey validates and normalizes keys and namespaces case-insensitively"):
    assertEquals(MemoryKey.normalizeKey("project/Arch/Sandbox"), "project/arch/sandbox")
    assertEquals(MemoryKey.normalizeKey("GLOBAL/Prefs/Style.v1"), "global/prefs/style.v1")
    assertEquals(MemoryKey.normalizeNamespace("project/"), "project")
    assertEquals(MemoryKey.normalizeNamespace("GLOBAL/Prefs/"), "global/prefs")
    assertEquals(MemoryKey.normalizePrefix("   "), "")
    assertEquals(MemoryKey.normalizePrefix("project/notes"), "project/notes")
    assert(MemoryKey.within("project/a/b", "project"))
    assert(MemoryKey.within("project/a/b", "project/a"))
    assert(!MemoryKey.within("project/ab", "project/a"))

    for bad <- List(
        "",
        "   ",
        "project",
        "global",
        "notes/foo",
        "/project/foo",
        "project/foo/",
        "project//foo",
        "project/../global/foo",
        "project/./foo",
        "project/foo\\bar",
        "project/.hidden",
        "project/-leading",
        "project/has space",
        "project/glob*",
        "project/bad\nkey",
        "project/a/b/c/d/e/f/g/h", // exceeds MaxDepth = 8
      )
    do intercept[IllegalArgumentException](MemoryKey.normalizeKey(bad))

  test("plain put, get, update, delete, auto-summary, and tag normalization"):
    val (store, _, _) = newStore()
    val t1 = Instant.parse("2026-12-04T10:00:00Z").nn
    val saved = store.putPlain(
      "project/build/mill",
      "# Mill notes\nUse ./mill app.test to run tests.",
      MemoryOptions(kind = MemoryKind.Procedure, tags = List("Build", "mill", "BUILD")),
      now = t1,
    )
    assertEquals(saved.key, "project/build/mill")
    assertEquals(saved.kind, MemoryKind.Procedure)
    assertEquals(saved.summary, "Mill notes")
    assertEquals(saved.tags, List("build", "mill"))
    assertEquals(saved.classified, false)
    assertEquals(saved.updatedAt, "2026-12-04T10:00:00Z")
    assert(store.exists("project/build/mill"))
    assert(!store.isEntryClassified("project/build/mill"))
    assertEquals(store.get("project/build/mill"), Some(saved))

    val t2 = Instant.parse("2026-12-04T11:00:00Z").nn
    val updated = store.putPlain(
      "project/build/mill",
      "Updated content",
      MemoryOptions(kind = MemoryKind.Fact, summary = "Custom summary"),
      now = t2,
    )
    assertEquals(updated.summary, "Custom summary")
    assertEquals(store.get("project/build/mill"), Some(updated))

    assert(store.delete("project/build/mill"))
    assert(!store.delete("project/build/mill"))
    assert(!store.exists("project/build/mill"))
    assertEquals(store.get("project/build/mill"), None)

  test("project memories are isolated per project root while global memories are shared"):
    val globalDir = TestEnv.tempDir("atc-mem-shared-global")
    val projA = TestEnv.tempDir("atc-mem-proj-a").toRealPath().nn
    val projB = TestEnv.tempDir("atc-mem-proj-b").toRealPath().nn
    val storeA = MemoryStore(globalDir, projA)
    val storeB = MemoryStore(globalDir, projB)

    storeA.putPlain("project/only-a", "A-data")
    storeA.putPlain("global/shared", "shared-data")
    storeB.putPlain("project/only-b", "B-data")

    assertEquals(storeA.get("project/only-a").map(_.content), Some("A-data"))
    assertEquals(storeA.get("project/only-b"), None)
    assertEquals(storeB.get("project/only-b").map(_.content), Some("B-data"))
    assertEquals(storeB.get("project/only-a"), None)
    assertEquals(storeB.get("global/shared").map(_.content), Some("shared-data"))

  test("classified partition is strictly separated, never derives summary from content, and refuses plain overwrite"):
    val (store, _, _) = newStore()
    store.putPlain("project/token", "initial plain")
    assert(!store.isEntryClassified("project/token"))

    val opts = store.prepareClassifiedSlot("project/token", MemoryOptions(kind = MemoryKind.Reference))
    assert(store.exists("project/token"))
    assert(store.isEntryClassified("project/token"))
    // Plain listing omits it immediately after promotion.
    assertEquals(store.list(includeClassified = false), Nil)

    store.commitClassifiedContent("project/token", "sk-super-secret-value", opts)
    val loaded = store.get("project/token").get
    assert(loaded.classified)
    assertEquals(loaded.content, "sk-super-secret-value")
    assertEquals(loaded.summary, "") // never auto-derived from secret content
    assertEquals(store.list(includeClassified = false), Nil)
    assertEquals(store.list(includeClassified = true).map(_.key), List("project/token"))

    // Plain write refuses to overwrite a classified entry.
    intercept[SecurityException](store.putPlain("project/token", "overwrite attempt"))
    assertEquals(store.get("project/token").map(_.content), Some("sk-super-secret-value"))

  test("stored files use owner-only POSIX permissions on Unix"):
    if !Platform.isWindows then
      val (store, _, _) = newStore()
      val opts = store.prepareClassifiedSlot("project/secrets/key", MemoryOptions())
      store.commitClassifiedContent("project/secrets/key", "secret-val", opts)
      val classifiedDir = store.projectScopeDir.resolve("classified").nn
      val file = classifiedDir.resolve(s"${MemoryStore.hashHex("project/secrets/key")}.json").nn
      val filePerms = Files.getPosixFilePermissions(file).nn.asScala.toSet
      assertEquals(filePerms, Set(PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE))
      val dirPerms = Files.getPosixFilePermissions(classifiedDir).nn.asScala.toSet
      assertEquals(
        dirPerms,
        Set(PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE, PosixFilePermission.OWNER_EXECUTE),
      )

  test("validation rejects bad tags, oversized summaries, oversized content, and NUL bytes"):
    val (store, _, _) = newStore()
    intercept[IllegalArgumentException](store.putPlain("project/a", "ok", MemoryOptions(summary = "x" * 201)))
    intercept[IllegalArgumentException](store.putPlain("project/a", "ok", MemoryOptions(tags = List("bad tag"))))
    intercept[IllegalArgumentException](
      store.putPlain("project/a", "ok", MemoryOptions(tags = (1 to 17).map(i => s"t$i").toList))
    )
    intercept[IllegalArgumentException](store.putPlain("project/a", "has\u0000nul"))
    intercept[IllegalArgumentException](store.putPlain("project/a", "a" * (MemoryStore.MaxContentBytes + 1)))

  test("corrupt files and tampered plain entries marked classified are handled safely"):
    val (store, _, _) = newStore()
    store.putPlain("project/good", "good content")
    val plainDir = store.projectScopeDir.resolve("plain").nn
    Files.writeString(plainDir.resolve("corrupt.json"), "{not json")
    Files.writeString(
      plainDir.resolve(s"${MemoryStore.hashHex("project/tampered")}.json"),
      """{"version":1,"key":"project/tampered","kind":"note","summary":"s","tags":[],"classified":true,"updatedAt":"","content":"secret"}""",
    )
    // Corrupt file is skipped quietly; tampered classified-flagged plain file is hidden from plain listing.
    assertEquals(store.list(includeClassified = false).map(_.key), List("project/good"))
    assertEquals(store.list(includeClassified = true).map(_.key), List("project/good", "project/tampered"))

  test("search ranks exact key, key match, metadata match, and content match"):
    val (store, _, _) = newStore()
    store.putPlain("project/scala", "unrelated body")
    store.putPlain("project/scala/tips", "unrelated body")
    store.putPlain("project/other", "unrelated body", MemoryOptions(tags = List("scala")))
    store.putPlain("project/deep", "mentions scala inside body", MemoryOptions(summary = "generic note"))
    store.putPlain("project/none", "nothing matching")

    val results = MemoryStore.search("scala", store.list(includeClassified = false))
    assertEquals(results.map(_.key), List("project/scala", "project/scala/tips", "project/other", "project/deep"))
    // Exact key query ranks `"project/scala"` (rank 0) ahead of `"project/scala/tips"` (rank 1).
    val exact = MemoryStore.search("project/scala", store.list(includeClassified = false))
    assertEquals(exact.map(_.key), List("project/scala", "project/scala/tips"))
    assertEquals(MemoryStore.search("", store.list(includeClassified = false)).size, 5)

  test("promptIndex includes only config-readable unclassified memories and respects caps"):
    val (store, _, _) = newStore()
    val t1 = Instant.parse("2026-12-04T09:00:00Z").nn
    val t2 = Instant.parse("2026-12-04T10:00:00Z").nn
    store.putPlain("project/older", "older note", now = t1)
    store.putPlain("project/newer", "newer note", now = t2)
    store.putPlain("project/secrets/hidden-by-rule", "secret plain file", now = t2)
    val cOpts = store.prepareClassifiedSlot("project/hidden-by-partition", MemoryOptions(summary = "secret"), now = t2)
    store.commitClassifiedContent("project/hidden-by-partition", "top-secret", cOpts, now = t2)
    store.putPlain("global/unreadable", "global note", now = t2)

    val policy = Policy(
      rules = Nil,
      baseCommands = Nil,
      baseHosts = Nil,
      prompter = _ => Decision.Deny,
      memoryRules = List(
        MemoryRule(MemoryPattern("project"), Some(Access.Write), None),
        MemoryRule(MemoryPattern("secrets"), None, Some(true)),
      ),
    )
    val index = store.promptIndex(policy)
    assertEquals(index.map(_.key), List("project/newer", "project/older"))
    assert(index.forall(!_.classified))

  test("list(includeClassified = false) omits colliding plain files without reading classified files"):
    val (store, _, _) = newStore()
    store.putPlain("project/visible", "plain visible")
    store.putPlain("project/shadowed", "stale plain copy")
    // Plant a colliding filename in `classified/` with invalid bytes; plain listing only checks filenames
    // so it must hide the colliding plain entry without attempting to read or decode the classified file.
    val classifiedDir = Files.createDirectories(store.projectScopeDir.resolve("classified")).nn
    Files.write(
      classifiedDir.resolve(s"${MemoryStore.hashHex("project/shadowed")}.json"),
      Array[Byte](0xff.toByte, 0xfe.toByte, '{'.toByte),
    )
    assertEquals(store.list(includeClassified = false).map(_.key), List("project/visible"))

  test("promptIndex cache reflects both store mutations and external disk changes"):
    val (store, _, _) = newStore()
    val policy = Policy(
      rules = Nil,
      baseCommands = Nil,
      baseHosts = Nil,
      prompter = _ => Decision.Deny,
      memoryRules = List(MemoryRule(MemoryPattern("project"), Some(Access.Write), None)),
    )
    assertEquals(store.promptIndex(policy), Nil)
    store.putPlain("project/first", "hello")
    assertEquals(store.promptIndex(policy).map(_.key), List("project/first"))
    // External write directly on disk invalidates the cached index.
    val plainDir = store.projectScopeDir.resolve("plain").nn
    val external = StoredMemory(
      "project/external",
      "from disk",
      atc.lib.MemoryKind.Note,
      "from disk",
      Nil,
      classified = false,
      "2026-12-06T00:00:00Z",
    )
    Files.writeString(
      plainDir.resolve(s"${MemoryStore.hashHex("project/external")}.json"),
      MemoryStore.encode(external)
    )
    assertEquals(store.promptIndex(policy).map(_.key).toSet, Set("project/first", "project/external"))
    store.delete("project/first")
    assertEquals(store.promptIndex(policy).map(_.key), List("project/external"))

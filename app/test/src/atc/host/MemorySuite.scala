package atc.host

import atc.TestEnv
import atc.lib.{Access as LibAccess, MemoryKind, MemoryOptions}
import atc.perms.*

class MemorySuite extends munit.FunSuite:
  private def makeEnv(rules: List[MemoryRule] = TestEnv.defaultMemoryRules): TestEnv =
    TestEnv(prefix = "atc-memory", memoryRules = rules)

  test("plain remember, recall, update, list, search, and forget round-trip"):
    val env = makeEnv()
    import env.given
    import env.host.*

    assertEquals(recall("project/arch/sandbox"), None)
    assert(!memoryExists("project/arch/sandbox"))
    assert(!isMemoryClassified("project/arch/sandbox"))

    remember(
      "project/arch/sandbox",
      "The sandbox uses Scala 3 capture checking and safe mode.",
      MemoryOptions(kind = MemoryKind.Fact, summary = "Sandbox architecture", tags = List("scala", "security")),
    )
    assert(memoryExists("project/arch/sandbox"))
    assert(!isMemoryClassified("project/arch/sandbox"))

    val rec = recall("project/arch/sandbox").get
    assertEquals(rec.key, "project/arch/sandbox")
    assertEquals(rec.kind, MemoryKind.Fact)
    assertEquals(rec.summary, "Sandbox architecture")
    assertEquals(rec.tags, List("scala", "security"))
    assert(!rec.classified)
    assert(rec.content.contains("capture checking"))

    assertEquals(listMemories().map(_.key), List("project/arch/sandbox"))
    assertEquals(listMemories("project/arch").map(_.key), List("project/arch/sandbox"))
    assertEquals(searchMemory("capture security").map(_.key), List("project/arch/sandbox"))
    assertEquals(searchMemory("nonexistent"), Nil)

    // MemoryEntry handle mirrors top-level operations.
    val handle = memoryEntry("project/arch/sandbox")
    assertEquals(handle.key, "project/arch/sandbox")
    assert(handle.exists)
    assert(!handle.isClassified)
    handle.write("Updated sandbox note")
    assertEquals(handle.read().map(_.content), Some("Updated sandbox note"))
    assert(handle.delete())
    assert(!memoryExists("project/arch/sandbox"))
    assert(!forget("project/arch/sandbox"))

  test("policy-classified namespaces refuse plain reads, writes, lists, and searches"):
    val env = makeEnv()
    import env.given
    import env.host.*

    assert(isMemoryClassified("project/secrets/api-key"))
    assert(isMemoryClassified("project/app/credentials/db"))
    assert(isMemoryClassified("project/private/notes"))

    val eWrite = intercept[SecurityException](remember("project/secrets/api-key", "plain-nope"))
    assert(eWrite.getMessage.nn.contains("rememberClassified"), eWrite.getMessage)

    val eRead = intercept[SecurityException](recall("project/secrets/api-key"))
    assert(eRead.getMessage.nn.contains("recallClassified"), eRead.getMessage)

    val eList = intercept[SecurityException](listMemories("project/secrets"))
    assert(eList.getMessage.nn.contains("listClassifiedMemories"), eList.getMessage)

    val eSearch = intercept[SecurityException](searchMemory("api", "project/secrets"))
    assert(eSearch.getMessage.nn.contains("searchClassifiedMemory"), eSearch.getMessage)

  test("rememberClassified and recallClassified round-trip and never leak to plain APIs"):
    val env = makeEnv()
    import env.given
    import env.host.*

    remember("project/public/note", "ordinary fact")
    rememberClassified(
      "project/secrets/token",
      classify("sk-live-98765"),
      MemoryOptions(kind = MemoryKind.Reference, summary = "vendor token", tags = List("vendor")),
    )
    // Sticky per-entry classification works even outside a policy-classified namespace.
    rememberClassified("project/notes/audit", classify("confidential audit finding"))

    assert(memoryExists("project/secrets/token"))
    assert(isMemoryClassified("project/secrets/token"))
    assert(memoryExists("project/notes/audit"))
    assert(isMemoryClassified("project/notes/audit"))

    // Plain reads, writes, lists, and searches never reveal classified entries.
    intercept[SecurityException](recall("project/secrets/token"))
    intercept[SecurityException](recall("project/notes/audit"))
    intercept[SecurityException](remember("project/notes/audit", "try downgrade"))
    assertEquals(listMemories().map(_.key), List("project/public/note"))
    assertEquals(searchMemory("vendor"), Nil)
    assertEquals(searchMemory("confidential"), Nil)
    assertEquals(searchMemory("sk-live"), Nil)

    // Classified reads, lists, and searches see both plain and classified entries inside Classified.
    val gotToken = recallClassified("project/secrets/token")
    assertEquals(gotToken.toString, "Classified(***)")
    assertEquals(TestEnv.reveal(gotToken).map(_.content), Some("sk-live-98765"))
    assertEquals(TestEnv.reveal(gotToken).map(_.classified), Some(true))

    val gotAudit = recallClassified("project/notes/audit")
    assertEquals(TestEnv.reveal(gotAudit).map(_.content), Some("confidential audit finding"))

    val gotPublic = recallClassified("project/public/note")
    assertEquals(TestEnv.reveal(gotPublic).map(_.content), Some("ordinary fact"))
    assertEquals(TestEnv.reveal(gotPublic).map(_.classified), Some(false))

    val allListed = TestEnv.reveal(listClassifiedMemories())
    assertEquals(allListed.map(_.key), List("project/notes/audit", "project/public/note", "project/secrets/token"))
    assertEquals(allListed.filter(_.classified).map(_.key), List("project/notes/audit", "project/secrets/token"))

    val foundPlainQuery = TestEnv.reveal(searchClassifiedMemory("sk-live-98765"))
    assertEquals(foundPlainQuery.map(_.key), List("project/secrets/token"))

    val foundClassifiedQuery = TestEnv.reveal(searchClassifiedMemory(classify("confidential")))
    assertEquals(foundClassifiedQuery.map(_.key), List("project/notes/audit"))

    // Failed Classified query short-circuits cleanly.
    val failedSearch = searchClassifiedMemory(classify("x").map[String](_ => throw RuntimeException("secret-err")))
    assert(ClassifiedImpl.unwrap(failedSearch).isFailure)

    // Deleting a classified memory requires only write access and does not reveal content.
    assert(forget("project/notes/audit"))
    assert(!memoryExists("project/notes/audit"))
    assert(!isMemoryClassified("project/notes/audit"))

  test(
    "rememberClassified is failure-blind for failed computations, oversized secrets, NUL bytes, and lone surrogates"
  ):
    val env = makeEnv()
    import env.given
    import env.host.*

    env.clearOutput()
    val failedComp = classify("TOP-SECRET").map[String](s => throw RuntimeException(s"leaked: $s"))
    rememberClassified("project/secrets/fail-comp", failedComp)
    assert(memoryExists("project/secrets/fail-comp"))
    assert(isMemoryClassified("project/secrets/fail-comp"))
    assertEquals(TestEnv.reveal(recallClassified("project/secrets/fail-comp")).map(_.content), Some(""))
    assertEquals(env.agentOut.toString, "")
    assert(env.userOut.toString.contains("failed computation"), env.userOut.toString)
    assert(!env.userOut.toString.contains("TOP-SECRET"), env.userOut.toString)

    // Oversized content, NUL character, and lone surrogate must all behave identically to the agent.
    env.clearOutput()
    rememberClassified("project/secrets/too-big", classify("x" * (atc.memory.MemoryStore.MaxContentBytes + 100)))
    rememberClassified("project/secrets/has-nul", classify("secret\u0000byte"))
    rememberClassified("project/secrets/bad-utf8", classify(0xd800.toChar.toString))
    for k <- List("project/secrets/too-big", "project/secrets/has-nul", "project/secrets/bad-utf8") do
      assert(memoryExists(k), k)
      assert(isMemoryClassified(k), k)
    assertEquals(env.agentOut.toString, "")
    assertEquals(env.userOut.toString.linesIterator.count(_.contains("writing memory")), 3)

    // Failed update on an existing classified entry preserves the prior value without throwing.
    rememberClassified("project/secrets/keep", classify("original-secret"))
    rememberClassified("project/secrets/keep", failedComp)
    assertEquals(TestEnv.reveal(recallClassified("project/secrets/keep")).map(_.content), Some("original-secret"))

  test("recallClassified on an unreadable or invalid key fails inside Classified"):
    val env = makeEnv()
    import env.given
    import env.host.*

    val denied = recallClassified("global/private-note")
    assertEquals(denied.toString, "Classified(***)")
    assert(ClassifiedImpl.unwrap(denied).isFailure)

    val badKey = recallClassified("not-a-valid-scope/foo")
    assertEquals(badKey.toString, "Classified(***)")
    assert(ClassifiedImpl.unwrap(badKey).isFailure)

  test("requestMemory opens a temporary scope, respects AllowOnce/AllowSession/Deny/locked, and invalidates on exit"):
    val env = makeEnv(
      List(
        MemoryRule(MemoryPattern("project"), Some(Access.Write), None),
        MemoryRule(MemoryPattern("global/locked"), Some(Access.None), None, locked = true),
      )
    )
    import env.given
    import env.host.*

    // Global memory is denied by default.
    val denied = intercept[SecurityException](recall("global/prefs/style"))
    assert(denied.getMessage.nn.contains("requestMemory"), denied.getMessage)

    // Locked namespace cannot be widened.
    intercept[SecurityException](requestMemory("global/locked", LibAccess.Read, "try") { recall("global/locked/x") })
    assert(env.requests.isEmpty)

    // AllowOnce grants inside the block and closes cleanly on exit.
    env.decisions = List(Decision.AllowOnce)
    var leaked: Option[atc.lib.MemoryEntry] = None
    requestMemory("global/prefs", LibAccess.Write, "save preference") {
      remember("global/prefs/style", "2-space indent")
      leaked = Some(memoryEntry("global/prefs/style"))
    }
    assertEquals(env.policy.openScopeCount, 0)
    assertEquals(env.requests.size, 1)
    assert(env.requests.head.isInstanceOf[MemoryRequest])
    // Escaped handle is rejected because its scope is closed.
    intercept[SecurityException](leaked.get.read())
    // Base scope still cannot read global/prefs after AllowOnce.
    intercept[SecurityException](recall("global/prefs/style"))

    // AllowSession persists on Base scope until revoked.
    env.decisions = List(Decision.AllowSession)
    val content = requestMemory("global/prefs", LibAccess.Read, "read prefs") {
      recall("global/prefs/style").map(_.content)
    }
    assertEquals(content, Some("2-space indent"))
    assertEquals(recall("global/prefs/style").map(_.content), Some("2-space indent"))
    assert(env.policy.sessionGrants.contains(SessionGrant.Memory("global/prefs", Access.Read)))

    env.policy.revoke(SessionGrant.Memory("global/prefs", Access.Read))
    intercept[SecurityException](recall("global/prefs/style"))

    // Deny throws without opening a scope.
    env.decisions = List(Decision.Deny)
    intercept[SecurityException](requestMemory("global/prefs", LibAccess.Read, "denied") { () })
    assertEquals(env.policy.openScopeCount, 0)

  test("listMemories refuses when no memory read rules are active"):
    val env = makeEnv(Nil)
    import env.given
    import env.host.*

    val e = intercept[SecurityException](listMemories())
    assert(e.getMessage.nn.contains("requestMemory"), e.getMessage)

  test("parallel tasks can safely read and write distinct memory keys concurrently"):
    val env = makeEnv()
    import env.given
    import env.host.*

    val keys = (1 to 12).map(i => s"project/par/k$i").toList
    parallel(keys.map(k => () => remember(k, s"value-$k")))
    val readBack = parallel(keys.map(k => () => recall(k).map(_.content)))
    assertEquals(readBack, keys.map(k => Some(s"value-$k")))

package atc

import atc.confine.{CommandSandbox, SandboxPlan, WindowsMxc}
import atc.confine.SandboxPlan.{Level, Restriction, Target}
import atc.perms.*
import atc.platform.{Platform, PlatformPath}

import java.net.{InetAddress, InetSocketAddress, ServerSocket}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.Base64
import scala.jdk.CollectionConverters.*

class WindowsMxcSuite extends munit.FunSuite:
  override val munitTimeout = scala.concurrent.duration.Duration(2, "min")

  private def temp(): Path = TestEnv.tempDir("atc-mxc-test").toRealPath().nn
  private def plan(root: Path, writable: Boolean = true): SandboxPlan =
    SandboxPlan(
      root,
      PlatformPath.userHome,
      if writable then Nil else List(root),
      if writable then List(root) else Nil,
      Nil,
      Nil,
      false,
      None,
      Nil
    )
  private def entries(value: ujson.Value, name: String): Set[String] = value(name).arr.map(_.str).toSet

  test("Windows policies preserve hidden subtrees even with more-specific grants"):
    val root = temp()
    val hidden = Files.createDirectories(root.resolve("secrets")).nn
    val child = Files.createDirectories(hidden.resolve("child")).nn
    val locked = Files.createDirectories(root.resolve("locked")).nn
    val protectedChild = Files.createDirectories(locked.resolve("nested")).nn
    val p = plan(root).copy(
      readable = List(child),
      writable = List(root, child, protectedChild),
      toolchain = List(child),
      restrictions =
        List(Restriction(Level.Secret, Target.Exact(hidden)), Restriction(Level.ReadOnly, Target.Exact(locked))),
    )
    val policy = WindowsMxc.filesystem(p, temp())
    assert(entries(policy, "deniedPaths")(hidden.toString))
    assert(!entries(policy, "readonlyPaths")(child.toString))
    assert(!entries(policy, "readwritePaths")(child.toString))
    assert(!entries(policy, "readwritePaths")(protectedChild.toString))
    assert(entries(policy, "readonlyPaths")(locked.toString))
    assert(entries(policy, "readwritePaths")(root.toString))

  test("read-only restrictions do not grant previously inaccessible paths"):
    val root = temp()
    val outside = temp()
    val p = plan(root).copy(restrictions = List(Restriction(Level.ReadOnly, Target.Exact(outside))))
    assert(!entries(WindowsMxc.filesystem(p, temp()), "readonlyPaths")(outside.toString))

  test("read-only Windows commands grant writes only to their scratch directory"):
    val root = temp()
    val scratch = temp()
    val policy = WindowsMxc.filesystem(plan(root, writable = false), scratch)
    assertEquals(entries(policy, "readwritePaths"), Set(scratch.toString))
    assert(entries(policy, "readonlyPaths")(root.toString))
    assert(entries(policy, "deniedPaths")(root.getRoot.toString))

  test("Windows masks ignored dependencies but does not emit nonexistent PSEC paths"):
    val root = temp()
    val secret = root.resolve("node_modules/pkg/.env").nn
    Files.createDirectories(secret.getParent)
    Files.writeString(secret, "classified")
    val missing = root.resolve("private").nn
    val p = plan(root).copy(restrictions =
      List(
        Restriction(Level.Secret, Target.Component(".env")),
        Restriction(Level.Hidden, Target.Exact(missing)),
      )
    )
    val policy = WindowsMxc.filesystem(p, temp())
    assert(entries(policy, "deniedPaths")(secret.toString))
    assert(!entries(policy, "deniedPaths")(missing.toString))
    val future = missing.resolve("future").nn
    val withMissingGrants = p.copy(readable = List(future), writable = List(root, future), locks = List(future))
    val rendered = WindowsMxc.filesystem(withMissingGrants, temp())
    assert(!entries(rendered, "readonlyPaths")(future.toString))
    assert(!entries(rendered, "readwritePaths")(future.toString))

  test("the evaluator policy has no project grant, writable root or network"):
    val work = temp()
    val jdk = temp()
    val stage = ProcessBuilder("java.exe", "-version").directory(work.toFile).nn
    stage.environment().nn.clear()
    val request = WindowsMxc.evaluatorRequest(stage, List(jdk, work))
    assertEquals(entries(request("filesystem"), "readwritePaths"), Set.empty[String])
    assert(entries(request("filesystem"), "readonlyPaths")(jdk.toString))
    assertEquals(request("network")("egress")("default").str, "deny")
    assertEquals(request("network")("ingress")("hostLoopback").str, "deny")
    assertEquals(request("process")("inheritDefaultEnv").bool, false)

  test("a network capability is refused instead of enabling general loopback"):
    val root = temp()
    val stage = ProcessBuilder("tool.exe").directory(root.toFile).nn
    val e = intercept[SecurityException](WindowsMxc.commandRequest(stage, plan(root).copy(network = true), temp()))
    assert(e.getMessage.nn.contains("withNetwork"))

  test("the native transport preserves argv and redirections without a host shell"):
    val root = temp()
    val stage = ProcessBuilder("tool.exe", "a & b", "", "a\"b\\").directory(root.toFile).nn
    stage.environment().nn.clear()
    stage.environment().nn.put("ATC_TEST_VALUE", "literal & %PATH%")
    stage.environment().nn.put("MXC_CONFIG_BASE64", "untrusted")
    stage.environment().nn.put("Temp", "untrusted temp")
    val request = WindowsMxc.commandRequest(stage, plan(root), temp())
    val output = root.resolve("output").nn.toFile
    stage.redirectOutput(output)
    val executor = temp().resolve("wxc-exec.exe").nn
    WindowsMxc.wrap(executor, stage, request)
    assertEquals(stage.command().nn.asScala.toList, List(executor.toString, "--config-env"))
    assertEquals(stage.directory(), executor.getParent.nn.toFile)
    assertEquals(request("process")("cwd").str, root.toString)
    assertEquals(stage.redirectOutput().nn.file(), output)
    assert(!stage.environment().nn.containsKey("ATC_TEST_VALUE"), "child values never enter the broker environment")
    val decoded =
      ujson.read(String(Base64.getDecoder.nn.decode(stage.environment().nn.get("MXC_CONFIG_BASE64")), UTF_8))
    assertEquals(decoded, request)
    assert(entries(decoded("process"), "env")("ATC_TEST_VALUE=literal & %PATH%"))
    assert(!entries(decoded("process"), "env").exists(_.startsWith("MXC_CONFIG_BASE64=")))
    val envNames = decoded("process")("env").arr.map(_.str.takeWhile(_ != '=').toUpperCase(java.util.Locale.ROOT))
    assertEquals(envNames.distinct.size, envNames.size, "Windows environment keys are case-insensitive")
    assertEquals(
      WindowsMxc.commandLine(List("tool.exe", "a & b", "", "a\"b\\")),
      "tool.exe \"a & b\" \"\" \"a\\\"b\\\\\""
    )
    val tooLarge = ujson.Obj("data" -> ("x" * 40_000))
    intercept[SecurityException](WindowsMxc.wrap(executor, stage, tooLarge))

  test("batch commands refuse expansions and cmd payloads retain their own quoting"):
    for argument <- List("%PATH%", "!name!", "a\" & exit", "a\nb") do
      intercept[IllegalArgumentException](WindowsMxc.commandLine(List("npm.cmd", argument)))
    val payload = "echo \"two words\""
    assert(WindowsMxc.commandLine(List("cmd.exe", "/d", "/s", "/c", payload)).endsWith("\"" + payload + "\""))
    // cmd.exe /c without /s inserts /s so outer quotes around the payload are stripped consistently.
    assertEquals(
      WindowsMxc.commandLine(List("cmd.exe", "/c", payload)),
      s"""cmd.exe /s /c "$payload""""
    )
    assertEquals(
      WindowsMxc.commandLine(List("cmd", "/d", "/c", payload)),
      s"""cmd /s /d /c "$payload""""
    )
    // A bare slash as argv.head does not throw NoSuchElementException.
    assertEquals(WindowsMxc.commandLine(List("/", "arg")), "/ arg")

  test("WindowsMxc preserves original env var casing while deduplicating case-insensitively"):
    val root = temp()
    val stage = ProcessBuilder("tool.exe").directory(root.toFile).nn
    stage.environment().nn.clear()
    stage.environment().nn.put("Path", "C:\\bin")
    stage.environment().nn.put("Custom_Key", "v1")
    stage.environment().nn.put("Temp", "old")
    val request = WindowsMxc.commandRequest(stage, plan(root), temp())
    val env = entries(request("process"), "env")
    assert(env("Path=C:\\bin"), env.toString)
    assert(env("Custom_Key=v1"), env.toString)
    assert(!env.exists(_.startsWith("Temp=")), env.toString)
    assert(env.exists(_.startsWith("TEMP=")), env.toString)

  private def supportedProbe: ujson.Obj = ujson.Obj(
    "tier" -> "base-container",
    "probes" -> ujson.Obj(
      "baseContainerSupportsDenyPaths" -> true,
      "uiCapabilities" -> ujson.Obj(
        "canBlockClipboardRead" -> true,
        "canBlockClipboardWrite" -> true,
        "canBlockInputInjection" -> true,
      ),
    ),
  )

  test("the capability probe launches with its request and parses stdout independently of diagnostics"):
    val root = temp()
    val executor = root.resolve(if Platform.isWindows then "probe.cmd" else "probe.sh").nn
    val json = ujson.write(supportedProbe)
    val script =
      if Platform.isWindows then
        s"""@echo off
           |if not "%~1"=="--config-env" exit /b 2
           |if not "%~2"=="--probe" exit /b 3
           |if not defined MXC_CONFIG_BASE64 exit /b 4
           |echo probe diagnostic 1>&2
           |echo $json
           |exit /b 0
           |""".stripMargin.replace("\n", "\r\n")
      else
        s"""#!/bin/sh
           |[ "$$1" = "--config-env" ] || exit 2
           |[ "$$2" = "--probe" ] || exit 3
           |[ -n "$$MXC_CONFIG_BASE64" ] || exit 4
           |echo probe diagnostic >&2
           |printf '%s\\n' '$json'
           |""".stripMargin
    Files.writeString(executor, script)
    if !Platform.isWindows then assert(executor.toFile.setExecutable(true))
    assertEquals(WindowsMxc.probe(executor, ujson.Obj("version" -> "1.0.0")), Right(()))
    Files.writeString(executor, script.replace(json, ujson.write(ujson.Obj("tier" -> "appcontainer"))))
    assert(WindowsMxc.probe(executor, ujson.Obj()).isLeft)
    val oversized = WindowsMxc.probe(executor, ujson.Obj("data" -> ("x" * 40_000)))
    assert(oversized.left.toOption.exists(_.contains("transport limit")), oversized.toString)

  test("capability detection fails closed for missing features and fallback tiers"):
    assertEquals(WindowsMxc.probeRefusal(supportedProbe), None)
    for tier <- List("appcontainer", "appcontainer-dacl", "unknown") do
      val result = supportedProbe
      result("tier") = tier
      assert(WindowsMxc.probeRefusal(result).nonEmpty)
    val old = supportedProbe
    old("probes")("baseContainerSupportsDenyPaths") = false
    assert(WindowsMxc.probeRefusal(old).nonEmpty)
    val acl = supportedProbe
    acl("needsDaclAugmentation") = true
    assert(WindowsMxc.probeRefusal(acl).nonEmpty)
    val ui = supportedProbe
    ui("probes")("uiCapabilities")("canBlockInputInjection") = false
    assert(WindowsMxc.probeRefusal(ui).nonEmpty)
    val error = supportedProbe
    error("error") = "policy unsupported"
    assertEquals(WindowsMxc.probeRefusal(error), Some("policy unsupported"))
    assert(WindowsMxc.probeRefusal(ujson.Obj()).nonEmpty)

  private lazy val nativeSandbox = CommandSandbox.detect("required")
  private def nativeEnv(mode: Mode): TestEnv =
    assume(Platform.isWindows, "native Windows enforcement")
    if ProcessEnvironment.get("ATC_REQUIRE_MXC_TESTS").contains("1") then
      assert(nativeSandbox.confined, nativeSandbox.describe)
    assume(nativeSandbox.confined, nativeSandbox.describe)
    val env = TestEnv(commandSandbox = nativeSandbox, commands = List("*"), mkRules = TestEnv.withSecrets)
    env.policy.mode = mode
    if mode == Mode.Isolate then env.policy.copyRoot = Some(env.root)
    env

  private def ps(env: TestEnv, script: String, readOnly: Boolean = false): lib.ProcessResult =
    import env.given
    val exe = Path.of(ProcessEnvironment.get("SystemRoot").get, "System32/WindowsPowerShell/v1.0/powershell.exe").nn
    val args = List("-NoProfile", "-NonInteractive", "-Command", "$ErrorActionPreference='Stop'; " + script)
    if readOnly then env.host.execReadOnly(ProcessFixture.line(exe.toString), args)
    else env.host.exec(ProcessFixture.line(exe.toString), args)

  private def literal(path: Path): String = "'" + path.toString.replace("'", "''") + "'"

  test("native Windows isolation writes the copy but denies outside files and classified reads"):
    val env = nativeEnv(Mode.Isolate)
    val outside = Files.writeString(temp().resolve("outside.txt"), "original").nn
    env.file(".env", "classified")
    env.file(".vscode/settings.json", "protected")
    val write = ps(env, "[IO.File]::WriteAllText('allowed.txt', 'allowed'); [IO.File]::ReadAllText('allowed.txt')")
    assertEquals(write.exitCode, 0, write.stderr)
    assertEquals(write.stdout.trim, "allowed")
    for operation <- List(
        s"[IO.File]::WriteAllText(${literal(outside)}, 'bad')",
        s"[IO.File]::ReadAllText(${literal(outside)})",
        "[IO.File]::ReadAllText('.env')",
        "[IO.File]::WriteAllText('.vscode/settings.json', 'bad')",
      )
    do
      val denied = ps(env, s"try { $operation; exit 99 } catch { exit 0 }")
      assertEquals(denied.exitCode, 0, denied.stderr)
    assertEquals(Files.readString(outside), "original")
    assertEquals(env.contents(".vscode/settings.json"), "protected")

  test("native Windows classified commands can read secrets only in their sealed scope"):
    val env = nativeEnv(Mode.Full)
    env.file(".env", "classified-value")
    import env.given
    val exe = Path.of(ProcessEnvironment.get("SystemRoot").get, "System32/WindowsPowerShell/v1.0/powershell.exe").nn
    val result = env.host.classified(using summon[lib.FileSystem], summon[lib.Exec])(
      (_: lib.Sealed, fs: lib.FileSystem, ex: lib.Exec) ?=>
        env.host.execReadOnly(
          ProcessFixture.line(exe.toString),
          List("-NoProfile", "-NonInteractive", "-Command", "[IO.File]::ReadAllText('.env')")
        ).stdout
    )
    assertEquals(TestEnv.reveal(result).trim, "classified-value")

  test("native Windows process cancellation ends its descendant tree"):
    val env = nativeEnv(Mode.Isolate)
    import env.given
    val exe = Path.of(ProcessEnvironment.get("SystemRoot").get, "System32/WindowsPowerShell/v1.0/powershell.exe").nn
    val script = s"""$$ErrorActionPreference = 'Stop'
      |$$info = New-Object Diagnostics.ProcessStartInfo
      |$$info.FileName = ${literal(exe)}
      |$$info.Arguments = '-NoProfile -NonInteractive -Command Start-Sleep -Seconds 60'
      |$$info.UseShellExecute = $$false
      |$$info.CreateNoWindow = $$true
      |$$p = [Diagnostics.Process]::Start($$info)
      |if ($$null -eq $$p) { throw 'The child did not start' }
      |[Console]::Out.WriteLine('PID:' + $$p.Id)
      |[Console]::Out.Flush()
      |Start-Sleep -Seconds 60
      |""".stripMargin.linesIterator.filter(_.nonEmpty).mkString("; ")
    val process = env.host.spawn(ProcessFixture.line(exe.toString, "-NoProfile", "-NonInteractive", "-Command", script))
    try
      val output = process.readUntil("PID:[0-9]+\\r?\\n", 20_000)
      val pid = "PID:([0-9]+)".r.findFirstMatchIn(output).get.group(1).nn.toLong
      def alive = java.lang.ProcessHandle.of(pid).nn.orElse(null) match
        case null => false
        case handle => handle.isAlive
      assert(alive, "the descendant must be running before cancellation")
      process.kill()
      val deadline = System.nanoTime() + java.util.concurrent.TimeUnit.SECONDS.toNanos(10)
      while alive && System.nanoTime() < deadline do Thread.sleep(25)
      assert(!alive, "the sandbox descendant survived cancellation")
    finally env.host.killProcesses()

  test("native Windows read-only commands cannot write the project or reach host loopback"):
    val env = nativeEnv(Mode.ReadOnly)
    env.file("read.txt", "readable")
    val read = ps(env, "[IO.File]::ReadAllText('read.txt')", readOnly = true)
    assertEquals(read.exitCode, 0, read.stderr)
    assertEquals(read.stdout.trim, "readable")
    val write =
      ps(env, "try { [IO.File]::WriteAllText('blocked.txt', 'x'); exit 99 } catch { exit 0 }", readOnly = true)
    assertEquals(write.exitCode, 0, write.stderr)
    assert(!env.existsOnDisk("blocked.txt"))
    val server = ServerSocket()
    try
      server.bind(InetSocketAddress(InetAddress.getLoopbackAddress.nn, 0))
      val connect = ps(
        env,
        s"try { $$c = New-Object Net.Sockets.TcpClient; $$c.Connect('localhost', ${server.getLocalPort}); exit 99 } catch { exit 0 }",
        readOnly = true
      )
      assertEquals(connect.exitCode, 0, connect.stderr)
    finally server.close()

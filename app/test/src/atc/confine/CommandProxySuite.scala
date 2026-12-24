package atc.confine

import atc.TestEnv
import atc.perms.{Decision, Mode, ScopeId}

import com.sun.net.httpserver.HttpServer

import java.io.{BufferedReader, InputStreamReader}
import java.net.{InetAddress, InetSocketAddress, Socket}
import java.nio.charset.StandardCharsets.UTF_8

class CommandProxySuite extends munit.FunSuite:
  @volatile private var webStarted = false
  @volatile private var lastHostHeader: String = ""
  @volatile private var lastConnectionHeader: String = ""

  /** A local web server answering every request with `hello` and recording request headers. */
  private lazy val web: HttpServer =
    val server = HttpServer.create(InetSocketAddress(InetAddress.getLoopbackAddress, 0), 0).nn
    server.createContext(
      "/",
      exchange =>
        lastHostHeader = Option(exchange.getRequestHeaders.nn.getFirst("Host")).getOrElse("")
        lastConnectionHeader = Option(exchange.getRequestHeaders.nn.getFirst("Connection")).getOrElse("")
        val body = "hello".getBytes(UTF_8)
        exchange.sendResponseHeaders(200, body.length.toLong)
        exchange.getResponseBody.nn.write(body)
        exchange.close()
    )
    server.start()
    webStarted = true
    server

  private def webPort: Int = web.getAddress.nn.getPort

  override def afterAll(): Unit = if webStarted then web.stop(0)

  /** Send `request` to the proxy and return everything it answers. */
  private def through(proxy: CommandProxy, request: String, afterwards: Option[String] = None): String =
    val socket = Socket(InetAddress.getLoopbackAddress, proxy.port)
    try
      socket.setSoTimeout(10_000)
      val out = socket.getOutputStream.nn
      out.write(request.getBytes(UTF_8))
      out.flush()
      val in = BufferedReader(InputStreamReader(socket.getInputStream.nn, UTF_8))
      afterwards match
        case None => Iterator.continually(in.readLine()).takeWhile(_ != null).mkString("\n")
        case Some(next) =>
          val status = in.readLine()
          Iterator.continually(in.readLine()).takeWhile(line => line != null && line.nonEmpty).foreach(_ => ())
          out.write(next.getBytes(UTF_8))
          out.flush()
          (status +: Iterator.continually(in.readLine()).takeWhile(_ != null).toList).mkString("\n")
    finally socket.close()

  private def networkEnv(hosts: List[String], denyHosts: List[String] = Nil): TestEnv =
    val env = TestEnv(hosts = hosts, denyHosts = denyHosts)
    env.policy.mode = Mode.Full
    env

  private def get(host: String) = s"GET / HTTP/1.1\r\nHost: $host\r\nConnection: close\r\n\r\n"

  test("the proxy forwards requests and opens tunnels to allowed hosts"):
    val env = networkEnv(List("127.0.0.1"))
    val proxy = CommandProxy.tcp(env.policy, ScopeId.Base, "curl")
    try
      val direct =
        through(proxy, s"GET http://127.0.0.1:$webPort/ HTTP/1.1\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n")
      assert(direct.startsWith("HTTP/1.1 200") && direct.endsWith("hello"), direct)
      val tunneled = through(proxy, s"CONNECT 127.0.0.1:$webPort HTTP/1.1\r\n\r\n", Some(get("127.0.0.1")))
      assert(tunneled.startsWith("HTTP/1.1 200 Connection Established") && tunneled.endsWith("hello"), tunneled)
    finally proxy.close()

  test("the proxy asks about a host the policy does not allow, and refuses it when denied"):
    val env = networkEnv(Nil)
    val proxy = CommandProxy.tcp(env.policy, ScopeId.Base, "curl")
    try
      val refused = through(proxy, s"CONNECT 127.0.0.1:$webPort HTTP/1.1\r\n\r\n")
      assert(refused.startsWith("HTTP/1.1 403"), refused)
      assertEquals(env.requests.size, 1, "one question")
      through(proxy, s"CONNECT 127.0.0.1:$webPort HTTP/1.1\r\n\r\n")
      assertEquals(env.requests.size, 1, "the answer holds for the rest of the command")
    finally proxy.close()

  test("with auto on, the proxy refuses a host the policy does not allow without asking"):
    val env = networkEnv(Nil)
    env.policy.auto = true
    val proxy = CommandProxy.tcp(env.policy, ScopeId.Base, "curl")
    try
      val refused = through(proxy, s"CONNECT 127.0.0.1:$webPort HTTP/1.1\r\n\r\n")
      assert(refused.startsWith("HTTP/1.1 403"), refused)
      assert(env.requests.isEmpty, "nobody was asked")
      assertEquals(env.policy.rejected.map(_._2), List("hosts 127.0.0.1"))
    finally proxy.close()

  test("a host approved once is reachable until the command ends"):
    val env = networkEnv(Nil)
    env.decisions = List(Decision.AllowOnce)
    val proxy = CommandProxy.tcp(env.policy, ScopeId.Base, "curl")
    val answer = through(proxy, s"CONNECT 127.0.0.1:$webPort HTTP/1.1\r\n\r\n", Some(get("127.0.0.1")))
    assert(answer.endsWith("hello"), answer)
    proxy.close()
    assertEquals(env.policy.openScopeCount, 0, "the once-grant's scope closes with the command")
    assert(!env.policy.hostAllowed(ScopeId.Base, "127.0.0.1"))

  test("an allowed name that resolves to this machine is refused, even under a bare wildcard grant"):
    for hosts <- List(List("localhost"), List("*")) do
      val env = networkEnv(hosts)
      val proxy = CommandProxy.tcp(env.policy, ScopeId.Base, "curl")
      try
        val answer = through(proxy, s"CONNECT localhost:$webPort HTTP/1.1\r\n\r\n")
        assert(answer.startsWith("HTTP/1.1 403") && answer.contains("local"), s"hosts=$hosts -> $answer")
      finally proxy.close()

  test("wildcard injection, obfuscated IPv4, bad ports, and bare-LF smuggling return 400"):
    val env = networkEnv(List("127.0.0.1"))
    val proxy = CommandProxy.tcp(env.policy, ScopeId.Base, "curl")
    try
      for bad <- List(
          "CONNECT *:443 HTTP/1.1\r\n\r\n",
          "CONNECT github.com*:443 HTTP/1.1\r\n\r\n",
          s"CONNECT 0x7f000001:$webPort HTTP/1.1\r\n\r\n",
          s"CONNECT 2130706433:$webPort HTTP/1.1\r\n\r\n",
          s"CONNECT 0177.0.0.1:$webPort HTTP/1.1\r\n\r\n",
          s"CONNECT 127.1:$webPort HTTP/1.1\r\n\r\n",
          "CONNECT 127.0.0.1:abc HTTP/1.1\r\n\r\n",
          "CONNECT 127.0.0.1:0 HTTP/1.1\r\n\r\n",
          "CONNECT 127.0.0.1:99999 HTTP/1.1\r\n\r\n",
          "CONNECT ::1:443 HTTP/1.1\r\n\r\n",
          s"GET http://127.0.0.1:$webPort/ HTTP/1.1\r\nX-Smuggle: a\nHost: evil\r\n\r\n",
        )
      do
        val answer = through(proxy, bad)
        assert(answer.startsWith("HTTP/1.1 400"), s"$bad -> $answer")
      assert(env.requests.isEmpty, "malformed targets must fail before prompting")
    finally proxy.close()

  test("case and trailing-dot variants share one cached prompt decision"):
    val env = networkEnv(Nil)
    val proxy = CommandProxy.tcp(env.policy, ScopeId.Base, "curl")
    try
      assert(through(proxy, "CONNECT Example.COM.:443 HTTP/1.1\r\n\r\n").startsWith("HTTP/1.1 403"))
      assert(through(proxy, "CONNECT example.com:443 HTTP/1.1\r\n\r\n").startsWith("HTTP/1.1 403"))
      assertEquals(env.requests.size, 1, "normalized host should be prompted only once")
    finally proxy.close()

  test("plain HTTP forwarding rewrites Host, forces Connection: close, and handles uppercase HTTP://"):
    val env = networkEnv(List("127.0.0.1"))
    val proxy = CommandProxy.tcp(env.policy, ScopeId.Base, "curl")
    try
      val direct = through(
        proxy,
        s"GET HTTP://127.0.0.1:$webPort/path?x=1 HTTP/1.1\r\nHost: evil.invalid\r\nConnection: keep-alive\r\n\r\n",
      )
      assert(direct.startsWith("HTTP/1.1 200") && direct.endsWith("hello"), direct)
      assertEquals(lastHostHeader, s"127.0.0.1:$webPort")
      assertEquals(lastConnectionHeader.toLowerCase(java.util.Locale.ROOT), "close")
    finally proxy.close()

  test("parseHttpTarget handles underscores in hostnames and rejects userinfo or whitespace in path"):
    assertEquals(
      CommandProxy.parseHttpTarget("http://my_service.local:8080/a?b=1"),
      Some(("my_service.local", 8080, "/a?b=1"))
    )
    assertEquals(CommandProxy.parseHttpTarget("http://user:pass@example.com/"), None)
    assertEquals(CommandProxy.parseHttpTarget("http://example.com/bad path"), None)

  test(
    "local() classifies loopback, RFC 1918, CGNAT, 0/8, IPv6 ULA/NAT64/6to4/Teredo as local and public IPs as remote"
  ):
    for ip <- List(
        "127.0.0.1",
        "169.254.169.254",
        "10.0.0.1",
        "172.16.0.1",
        "192.168.1.1",
        "100.64.0.1",
        "100.100.100.200",
        "0.0.0.1",
        "::1",
        "fe80::1",
        "fd00:ec2::254",
        "fc00::1",
        "64:ff9b::127.0.0.1",
        "2002:7f00:1::1",
        "2001:0::1",
      )
    do assert(CommandProxy.local(InetAddress.getByName(ip).nn), ip)
    for ip <- List("1.1.1.1", "8.8.8.8", "93.184.216.34", "2606:4700:4700::1111") do
      assert(!CommandProxy.local(InetAddress.getByName(ip).nn), ip)

  test("resolve enforces denyHosts on resolved IP addresses"):
    val env = networkEnv(hosts = List("localhost"), denyHosts = List("127.0.0.1", "::1"))
    val proxy = CommandProxy.tcp(env.policy, ScopeId.Base, "curl")
    try
      val answer = through(proxy, s"CONNECT localhost:$webPort HTTP/1.1\r\n\r\n")
      assert(answer.startsWith("HTTP/1.1 403") && answer.contains("denyHosts"), answer)
    finally proxy.close()

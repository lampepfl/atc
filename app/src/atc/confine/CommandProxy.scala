package atc.confine

import atc.Threads
import atc.concurrent.Locks.withLock
import atc.perms.{GlobMatcher, Policy, ScopeId}

import java.io.{InputStream, OutputStream}
import java.net.{
  Inet4Address,
  Inet6Address,
  InetAddress,
  InetSocketAddress,
  Socket,
  StandardProtocolFamily,
  UnixDomainSocketAddress,
}
import java.nio.ByteBuffer
import java.nio.channels.{ServerSocketChannel, SocketChannel}
import java.nio.charset.StandardCharsets.ISO_8859_1
import java.nio.file.{Files, Path}
import java.util.Locale
import java.util.concurrent.{ConcurrentHashMap, Semaphore}
import java.util.concurrent.locks.ReentrantLock
import scala.collection.mutable
import scala.util.control.NonFatal

/** The only way out for a confined command that may use the network: an HTTP proxy,
  * one per command, that opens `CONNECT` tunnels and forwards absolute-form HTTP
  * requests to the hosts the policy allows in the command's scope. A host not
  * allowed yet goes through `Policy.requestNet`, which asks the user in an
  * interactive session; a "once" approval lasts until the command ends.
  *
  * Names are resolved here, not in the sandbox, and a name that resolves to a
  * loopback, private, link-local, CGNAT, ULA, wildcard or multicast address is
  * refused unless that address itself is explicitly allowed (never via bare `*`),
  * so an allowed name cannot be pointed at a service on this machine, a private
  * network, or a cloud metadata endpoint. The proxy listens on a loopback port
  * (macOS) or a Unix socket that is mounted into the sandbox (Linux). */
final class CommandProxy private (server: ServerSocketChannel, policy: Policy, scope: ScopeId, command: String)
    extends AutoCloseable:
  private val decisionLock = ReentrantLock()
  private val scopeLock = ReentrantLock()
  private val decisions = mutable.Map.empty[String, Boolean]
  private val grantedScopes = mutable.ListBuffer[ScopeId]()
  private val connections = ConcurrentHashMap.newKeySet[AutoCloseable]().nn
  private val slots = Semaphore(CommandProxy.MaxConnections)
  @volatile private var closed = false

  /** The loopback port, for a TCP listener. */
  val port: Int = server.getLocalAddress match
    case address: InetSocketAddress => address.getPort
    case _ => -1

  private val socketFile: Option[Path] = server.getLocalAddress match
    case unix: UnixDomainSocketAddress => Some(unix.getPath.nn)
    case _ => None

  private def start(): CommandProxy =
    Threads.startVirtual("atc-command-proxy"): () =>
      while !closed do
        try
          val client = server.accept().nn
          if closed || !slots.tryAcquire() then
            try client.close()
            catch case NonFatal(_) => ()
          else
            connections.add(client)
            if closed then
              connections.remove(client)
              slots.release()
              try client.close()
              catch case NonFatal(_) => ()
            else
              Threads.startVirtual("atc-command-proxy-connection"): () =>
                try serve(client)
                finally slots.release()
        catch case NonFatal(_) => ()
    this

  def close(): Unit =
    closed = true
    try server.close()
    catch case NonFatal(_) => ()
    connections.forEach(c =>
      try c.close()
      catch case NonFatal(_) => ()
    )
    connections.clear()
    scopeLock.withLock:
      grantedScopes.foreach(policy.closeScope)
      grantedScopes.clear()
    socketFile.foreach: path =>
      try Files.deleteIfExists(path)
      catch case NonFatal(_) => ()

  private def serve(client: SocketChannel): Unit =
    try
      val in = CommandProxy.input(client)
      val out = CommandProxy.output(client)
      CommandProxy.readHead(in, client) match
        case None => ()
        case Some((head, rest)) =>
          // Reject bare CR or LF so a client cannot smuggle headers past CRLF splitting.
          if head.replace("\r\n", "").exists(c => c == '\r' || c == '\n') then
            refuse(out, 400, "malformed request headers (bare CR/LF)")
          else
            val lines = head.split("\r\n", -1).toList
            lines.headOption.map(_.split(' ')) match
              case Some(Array("CONNECT", target, version)) if version.startsWith("HTTP/") =>
                CommandProxy.hostPort(target, 443) match
                  case None => refuse(out, 400, "invalid CONNECT target")
                  case Some((host, port)) =>
                    open(host, port, out).foreach: upstream =>
                      out.write("HTTP/1.1 200 Connection Established\r\n\r\n".getBytes(ISO_8859_1))
                      out.flush()
                      if rest.nonEmpty then upstream.getOutputStream.nn.write(rest)
                      tunnel(in, out, upstream)
              case Some(Array(method, target, version))
                  if version.startsWith("HTTP/") && target.regionMatches(true, 0, "http://", 0, 7) =>
                CommandProxy.parseHttpTarget(target) match
                  case None => refuse(out, 400, "invalid http:// request target")
                  case Some((host, port, path)) =>
                    open(host, port, out).foreach: upstream =>
                      val cleanHost = GlobMatcher.normalizeHost(host)
                      val hostHeader =
                        val rendered = if cleanHost.contains(':') then s"[$cleanHost]" else cleanHost
                        if port == 80 then rendered else s"$rendered:$port"
                      val headers = lines.drop(1).filterNot: line =>
                        val lower = line.toLowerCase(Locale.ROOT)
                        lower.startsWith("proxy-") || lower.startsWith("host:") ||
                        lower.startsWith("connection:") || lower.startsWith("keep-alive:")
                      val rewritten =
                        (s"$method $path $version" :: s"Host: $hostHeader" :: "Connection: close" :: headers)
                          .mkString("", "\r\n", "\r\n\r\n")
                      upstream.getOutputStream.nn.write(rewritten.getBytes(ISO_8859_1) ++ rest)
                      tunnel(in, out, upstream)
              case _ => refuse(out, 400, "only CONNECT and absolute-form http:// requests are proxied")
    catch case NonFatal(_) => ()
    finally
      connections.remove(client)
      try client.close()
      catch case NonFatal(_) => ()

  /** Connect to `host:port` if the policy allows it; otherwise answer the client and return nothing. */
  private def open(host: String, port: Int, out: OutputStream): Option[Socket] =
    CommandProxy.normalizeAndValidateHost(host) match
      case None =>
        refuse(out, 400, "the request names no valid host")
        None
      case Some(name) if !permitted(name) =>
        refuse(
          out,
          403,
          s"atc: $name is not an allowed host for commands (add it to \"hosts\" or approve it when asked)"
        )
        None
      case Some(name) =>
        CommandProxy.resolve(
          name,
          ip => policy.hostDenied(ip).isEmpty,
          literal => policy.hostAllowedExplicitly(scope, literal) || literalGranted(literal),
        ) match
          case Left(reason) =>
            refuse(out, 403, s"atc: $name $reason")
            None
          case Right(address) =>
            val socket = Socket()
            try
              connections.add(socket)
              if closed then throw java.io.IOException("command finished")
              socket.connect(InetSocketAddress(address, port), CommandProxy.ConnectTimeoutMs)
              Some(socket)
            catch
              case NonFatal(e) =>
                connections.remove(socket)
                try socket.close()
                catch case NonFatal(_) => ()
                refuse(out, 502, s"atc: cannot connect to $name:$port (${Option(e.getMessage).getOrElse(e.toString)})")
                None

  /** Whether the policy allows `host`, asking the user once per normalized host and command when it does not yet. */
  private def permitted(host: String): Boolean =
    if closed then false
    else if policy.hostAllowed(scope, host) then true
    else
      decisionLock.withLock:
        !closed && decisions.getOrElseUpdate(host, ask(host))

  private def ask(host: String): Boolean =
    try
      val child = policy.requestNet(scope, List(host), s"a command (${command.take(200)}) connects to $host")
      // The command may have ended while the user was answering. Never retain a
      // grant after close, or block process cleanup waiting for a prompt.
      scopeLock.withLock:
        if closed then policy.closeScope(child) else grantedScopes += child
        !closed
    catch case NonFatal(_) => false

  private def literalGranted(literal: String): Boolean =
    scopeLock.withLock(grantedScopes.exists(s => policy.hostAllowedExplicitly(s, literal)))

  private def refuse(out: OutputStream, status: Int, reason: String): Unit =
    val body = reason.getBytes(ISO_8859_1)
    val text = status match
      case 403 => "Forbidden"
      case 502 => "Bad Gateway"
      case _ => "Bad Request"
    out.write(
      s"HTTP/1.1 $status $text\r\nContent-Type: text/plain\r\nContent-Length: ${body.length}\r\nConnection: close\r\n\r\n"
        .getBytes(ISO_8859_1) ++ body
    )
    out.flush()

  /** Copy both directions until either side closes. */
  private def tunnel(clientIn: InputStream, clientOut: OutputStream, upstream: Socket): Unit =
    val back = Threads.startVirtual("atc-command-proxy-pump"): () =>
      CommandProxy.pump(upstream.getInputStream.nn, clientOut)
      try clientOut.close()
      catch case NonFatal(_) => ()
    try
      CommandProxy.pump(clientIn, upstream.getOutputStream.nn)
      try upstream.shutdownOutput()
      catch case NonFatal(_) => ()
      try back.join()
      catch case _: InterruptedException => Thread.currentThread().interrupt()
    finally
      connections.remove(upstream)
      try upstream.close()
      catch case NonFatal(_) => ()

object CommandProxy:
  private val ConnectTimeoutMs = 10_000
  private val ReadHeadTimeoutMs = 15_000L
  private val MaxHeadBytes = 64 * 1024
  private val MaxConnections = 64

  /** A proxy listening on a loopback TCP port. */
  def tcp(policy: Policy, scope: ScopeId, command: String): CommandProxy =
    val server = ServerSocketChannel.open().nn
    server.bind(InetSocketAddress(InetAddress.getLoopbackAddress, 0))
    CommandProxy(server, policy, scope, command).start()

  /** A proxy listening on the Unix socket `socket`. */
  def unix(socket: Path, policy: Policy, scope: ScopeId, command: String): CommandProxy =
    val server = ServerSocketChannel.open(StandardProtocolFamily.UNIX).nn
    server.bind(UnixDomainSocketAddress.of(socket))
    CommandProxy(server, policy, scope, command).start()

  /** The request head (without the blank line) and the bytes read after it, bounded in size and time. */
  private def readHead(in: InputStream, client: SocketChannel): Option[(String, Array[Byte])] =
    val timer = Threads.startVirtual("atc-command-proxy-head-timeout"): () =>
      try
        Thread.sleep(ReadHeadTimeoutMs)
        try client.close()
        catch case NonFatal(_) => ()
      catch case _: InterruptedException => ()
    try
      val buffer = java.io.ByteArrayOutputStream()
      val chunk = new Array[Byte](4096)
      var result: Option[(String, Array[Byte])] = None
      var done = false
      while !done do
        val count = in.read(chunk)
        if count < 0 then done = true
        else
          buffer.write(chunk, 0, count)
          val bytes = buffer.toByteArray.nn
          val end = String(bytes, ISO_8859_1).indexOf("\r\n\r\n")
          if end >= 0 then
            result = Some((String(bytes, 0, end, ISO_8859_1), bytes.drop(end + 4)))
            done = true
          else if bytes.length > MaxHeadBytes then done = true
      result
    finally timer.interrupt()

  /** Parse `host:port` (including bracketed IPv6) with a default port; rejects bad ports and empty hosts. */
  private[confine] def hostPort(target: String, defaultPort: Int): Option[(String, Int)] =
    if target.isEmpty then None
    else if target.startsWith("[") then
      val close = target.indexOf(']')
      if close <= 1 then None
      else
        val host = target.substring(0, close + 1)
        val rest = target.substring(close + 1)
        if rest.isEmpty then Some((host, defaultPort))
        else if rest.startsWith(":") then
          rest.drop(1).toIntOption.filter(p => p >= 1 && p <= 65535).map(p => (host, p))
        else None
    else
      val colon = target.lastIndexOf(':')
      if colon == 0 then None
      else if colon > 0 && target.indexOf(':') == colon then
        val host = target.substring(0, colon)
        target.substring(colon + 1).toIntOption.filter(p => p >= 1 && p <= 65535).map(p => (host, p))
      else if colon >= 0 then None // unbracketed IPv6 or extra colons
      else Some((target, defaultPort))

  /** Parse an absolute-form `http://authority[/path][?query]` target without tripping on underscores. */
  private[confine] def parseHttpTarget(target: String): Option[(String, Int, String)] =
    val afterScheme = target.substring(7)
    val slash = afterScheme.indexOf('/')
    val query = afterScheme.indexOf('?')
    val cut =
      if slash >= 0 && query >= 0 then math.min(slash, query)
      else if slash >= 0 then slash
      else query
    val (authority, rawPath) =
      if cut < 0 then (afterScheme, "/")
      else if afterScheme.charAt(cut) == '?' then (afterScheme.substring(0, cut), "/" + afterScheme.substring(cut))
      else (afterScheme.substring(0, cut), afterScheme.substring(cut))
    val path = rawPath.takeWhile(_ != '#')
    if authority.contains('@') || path.exists(c => c <= ' ' || c == 0x7f) then None
    else hostPort(authority, 80).map((h, p) => (h, p, path))

  /** Validate and normalize a host string before policy checks, prompts, or DNS resolution.
    * Rejects glob wildcards, whitespace, control characters, unmatched brackets, and obfuscated
    * numeric IPv4 spellings (`0x7f000001`, `2130706433`, `0177.0.0.1`). */
  private[confine] def normalizeAndValidateHost(raw: String): Option[String] =
    val bracketed = raw.startsWith("[") && raw.endsWith("]")
    if (raw.contains('[') || raw.contains(']')) && !bracketed then return None
    val unwrapped = if bracketed then raw.substring(1, raw.length - 1) else raw
    val rawLower = unwrapped.trim.toLowerCase(Locale.ROOT).stripSuffix(".")
    if rawLower.isEmpty || rawLower.length > 253 then return None
    if rawLower.exists(c => c <= ' ' || c >= 0x7f || "*?/\\@%[]".contains(c)) then return None
    // Reject obfuscated single-integer, shorthand, hex, or octal IPv4 forms BEFORE
    // `GlobMatcher.normalizeHost` canonicalizes them to dotted decimal.
    if !bracketed && !rawLower.contains(':') then
      val rawLabels = rawLower.split("\\.", -1)
      if rawLabels.exists(l => l.isEmpty || l.length > 63 || !l.forall(c => c.isLetterOrDigit || c == '-' || c == '_'))
      then return None
      val allNumericLike = rawLabels.forall(l =>
        l.forall(_.isDigit) ||
          (l.startsWith("0x") && l.length > 2 && l.drop(2).forall(c => "0123456789abcdef".contains(c)))
      )
      if allNumericLike then
        val validDecimalIpv4 =
          rawLabels.length == 4 && rawLabels.forall(l =>
            l.forall(_.isDigit) && (l.length == 1 || !l.startsWith("0")) &&
              l.toIntOption.exists(n => n >= 0 && n <= 255)
          )
        if !validDecimalIpv4 then return None
    val name = GlobMatcher.normalizeHost(unwrapped)
    if name.isEmpty || name.length > 253 then return None
    if name.exists(c => c <= ' ' || c >= 0x7f || "*?/\\@%[]".contains(c)) then return None
    if bracketed || name.contains(':') then
      // Must be a valid IPv6 literal (no zone id `%`, only hex digits, `:` and `.`).
      if !name.contains(':') || !name.forall(c => "0123456789abcdef:.".contains(c)) then return None
      try
        val parsed = InetAddress.getByName(s"[$name]")
        Option.when(parsed.isInstanceOf[Inet6Address])(name)
      catch case NonFatal(_) => None
    else Some(name)

  /** The first address of `host` that is not denied and not local (unless `allowedLiteral` explicitly permits it). */
  private[confine] def resolve(
    host: String,
    notDenied: String => Boolean,
    allowedLiteral: String => Boolean,
  ): Either[String, InetAddress] =
    try
      val addresses = InetAddress.getAllByName(host).nn.toList.map(_.nn)
      val nonDenied = addresses.filter(a => notDenied(a.getHostAddress.nn))
      if nonDenied.isEmpty then Left("resolves only to addresses refused by denyHosts")
      else
        nonDenied
          .find(a => !local(a) || allowedLiteral(a.getHostAddress.nn))
          .toRight(
            "resolves only to local, private or link-local addresses, which commands may not reach through a name"
          )
    catch case NonFatal(e) => Left(s"cannot be resolved (${Option(e.getMessage).getOrElse(e.toString)})")

  /** Loopback, link-local (cloud metadata), RFC 1918 private, CGNAT (`100.64.0.0/10`),
    * `0.0.0.0/8`, IPv6 ULA (`fc00::/7`, AWS IPv6 IMDS), NAT64/6to4/Teredo, wildcard,
    * and multicast addresses. */
  private[confine] def local(address: InetAddress): Boolean =
    if address.isLoopbackAddress || address.isLinkLocalAddress || address.isAnyLocalAddress ||
      address.isMulticastAddress || address.isSiteLocalAddress
    then true
    else
      address match
        case v4: Inet4Address =>
          val b = v4.getAddress.nn
          val b0 = b(0) & 0xff
          val b1 = b(1) & 0xff
          b0 == 0 || // 0.0.0.0/8
          (b0 == 100 && (b1 & 0xc0) == 64) || // 100.64.0.0/10 (CGNAT / Alibaba IMDS)
          (b0 == 192 && b1 == 0 && (b(2) & 0xff) == 0) || // 192.0.0.0/24
          (b0 == 198 && (b1 == 18 || b1 == 19)) // 198.18.0.0/15
        case v6: Inet6Address =>
          val b = v6.getAddress.nn
          val b0 = b(0) & 0xff
          val b1 = b(1) & 0xff
          val b2 = b(2) & 0xff
          val b3 = b(3) & 0xff
          (b0 & 0xfe) == 0xfc || // fc00::/7 (Unique Local Addresses, incl. fd00:ec2::254)
          (b0 == 0x00 && b1 == 0x64 && b2 == 0xff && b3 == 0x9b) || // 64:ff9b::/32 (NAT64)
          (b0 == 0x20 && b1 == 0x02) || // 2002::/16 (6to4)
          (b0 == 0x20 && b1 == 0x01 && b2 == 0x00 && b3 == 0x00) // 2001:0000::/32 (Teredo)
        case _ => false

  /** Streams over a blocking socket channel that call its `read` and `write` directly.
    * `Channels.newInputStream`/`newOutputStream` hold the channel's blocking lock while a
    * read waits, so a tunnel could not write to the client while waiting for its next bytes. */
  private def input(channel: SocketChannel): InputStream = new InputStream:
    def read(): Int =
      val one = new Array[Byte](1)
      if read(one, 0, 1) < 0 then -1 else one(0) & 0xff
    override def read(bytes: Array[Byte], offset: Int, length: Int): Int =
      if length == 0 then 0 else channel.read(ByteBuffer.wrap(bytes, offset, length))
    override def close(): Unit = channel.close()

  private def output(channel: SocketChannel): OutputStream = new OutputStream:
    def write(byte: Int): Unit = write(Array(byte.toByte), 0, 1)
    override def write(bytes: Array[Byte], offset: Int, length: Int): Unit =
      val buffer = ByteBuffer.wrap(bytes, offset, length)
      while buffer.hasRemaining do channel.write(buffer)
    override def close(): Unit = channel.close()

  private def pump(in: InputStream, out: OutputStream): Unit =
    val buffer = new Array[Byte](16384)
    try
      var count = in.read(buffer)
      while count >= 0 do
        out.write(buffer, 0, count)
        out.flush()
        count = in.read(buffer)
    catch case NonFatal(_) => ()

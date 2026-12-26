package atc.client

class ClientOptionsSuite extends munit.FunSuite:
  test("commands without a terminal UI are the server program's own"):
    for args <- List(
        List("--help"),
        List("-C", "/x", "-v"),
        List("--server"),
        List("--ide"),
        List("--init"),
        List("--output", "json", "-p", "hi"),
        List("--output=JSON", "-p", "hi"),
      )
    do assertEquals(ClientOptions.of(args), None, args.mkString(" "))

  test("a flag that is another flag's value is text"):
    assertEquals(ClientOptions.of(List("-p", "--help")), Some(ClientOptions(prompt = true)))
    assertEquals(ClientOptions.of(List("-C", "-p")), Some(ClientOptions()))
    assertEquals(ClientOptions.of(List("--prompt=--server")), Some(ClientOptions(prompt = true)))

  test("an interactive client attaches the images itself, a scripted run leaves them to the server"):
    val args = List("-i", "a.png", "-m", "gpt", "--image=b.png", "-C", "-i")
    val options = ClientOptions.of(args).get
    assertEquals(options, ClientOptions(images = List("a.png", "b.png")))
    assertEquals(options.serverArguments(args, "menus"), List("--server", "--client", "menus", "-m", "gpt", "-C", "-i"))
    val scripted = List("-p", "look", "-i", "a.png")
    assertEquals(
      ClientOptions.of(scripted).get.serverArguments(scripted, "plain"),
      List("--server", "--client", "plain") ++ scripted,
    )

  test("what the client does not know goes to the server, which reports it"):
    val args = List("--nope", "x")
    assertEquals(ClientOptions.of(args).map(_.serverArguments(args, "menus").drop(3)), Some(args))

  test("user-supplied --client is stripped and --output uses last-wins semantics"):
    val withClient = List("--client", "panels", "--client=plain", "-m", "gpt")
    val opts = ClientOptions.of(withClient).get
    assertEquals(opts.serverArguments(withClient, "menus"), List("--server", "--client", "menus", "-m", "gpt"))
    assertEquals(
      ClientOptions.of(List("--output", "json", "--output", "text", "-p", "hi")),
      Some(ClientOptions(prompt = true))
    )
    assertEquals(
      ClientOptions.of(List("--output", "text", "--output", "json", "-p", "hi")),
      None,
    )

  test("--auto-reject with or without seconds forwards to the terminal server and yields to --ide"):
    for args <- List(List("--auto-reject"), List("--auto-reject", "30"), List("--auto-reject=45")) do
      assertEquals(ClientOptions.of(args).map(_.serverArguments(args, "menus").drop(3)), Some(args))
    assertEquals(ClientOptions.of(List("--auto-reject", "-p", "hi")), Some(ClientOptions(prompt = true)))
    assertEquals(ClientOptions.of(List("--auto-reject", "--ide")), None)

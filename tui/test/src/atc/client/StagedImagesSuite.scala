package atc.client

import atc.protocol.{ClientMessage, ImageInfo, ServerEvent}
import atc.ui.{Ansi, TestTerminal, Tui}

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets.UTF_8

/** Unit tests for [[StagedImages]]: `/image` subcommands, `-i` CLI attachment, clipboard/path
  * paste heuristics, slot accounting, completions, and formatting. */
class StagedImagesSuite extends munit.FunSuite:
  private def sample(name: String, w: Int = 10, h: Int = 8, bytes: Int = 512) =
    ImageInfo(name, "image/png", w, h, bytes, "data:image/png;base64,AAAA")

  private def withStaged(
    plain: Boolean = false,
    max: Int = 2,
    confirm: String => Boolean = _ => false,
  )(
    handler: ClientMessage.LoadImages => Option[ServerEvent]
  )(body: (StagedImages, Tui, () => String, scala.collection.mutable.ListBuffer[ClientMessage.LoadImages]) => Unit)
    : Unit =
    val out = ByteArrayOutputStream()
    val term = TestTerminal.open(100, 24, out, plain = plain)
    val tui = Tui(term, historyFile = None, enterDelayNanos = 0L, env = _ => None)
    tui.maxImages = max
    val requests = scala.collection.mutable.ListBuffer.empty[ClientMessage.LoadImages]
    val images = StagedImages(
      tui,
      build =>
        val req = build("req")
        requests += req
        handler(req)
      ,
      confirm,
    )
    try body(images, tui, () => Ansi.Sgr.replaceAllIn(out.toString(UTF_8), ""), requests)
    finally tui.close()

  test("/image list, paste, rm, clear, and error handling"):
    withStaged(max = 2)(req =>
      if req.clipboard then Some(ServerEvent.ImagesLoaded(req.requestId, List(sample("clip.png"))))
      else Some(ServerEvent.ImagesLoaded(req.requestId, req.paths.map(sample(_))))
    ): (imgs, _, screen, _) =>
      imgs.run("")
      assert(screen().contains("No images staged"), screen())
      imgs.run("a.png")
      imgs.run("paste")
      assertEquals(imgs.count, 2)
      assertEquals(imgs.complete(List("")), List("paste", "clear", "rm"))
      assertEquals(imgs.complete(List("rm", "")), List("all", "1", "2"))
      imgs.run("")
      assert(screen().contains("Staged images (2/2):") && screen().contains("1. a.png"), screen())
      imgs.run("paste") // already at max
      assert(screen().contains("At most 2 images"), screen())
      imgs.run("rm nope")
      assert(screen().contains("Invalid image number"), screen())
      imgs.run("rm 9")
      assert(screen().contains("No staged image #9"), screen())
      imgs.run("rm")
      assert(screen().contains("Usage: /image rm"), screen())
      imgs.run("rm 1")
      assertEquals(imgs.staged.map(_.label), List("clip.png"))
      imgs.run("clear")
      assertEquals(imgs.count, 0)
      imgs.run("clear")
      assert(screen().contains("No images staged."), screen())

  test("attachCli passes literal=true and respects plain terminal confirmation behavior"):
    withStaged(plain = true)(req => Some(ServerEvent.ImagesLoaded(req.requestId, classified = req.paths))):
      (imgs, _, screen, reqs) =>
        imgs.attachCli(List("secrets/id.png"))
        assertEquals(reqs.size, 1)
        assert(reqs.head.literal, "CLI -i paths must be sent as literal paths")
        assert(!reqs.head.allowClassified)
        assert(screen().contains("confirm explicitly with /image secrets/id.png"), screen())

  test("pastedPaths skips non-image/oversized text, enforces room, and reports classified blocks"):
    withStaged(max = 2)(req =>
      req.text match
        case Some(t) if t.contains("two.png") =>
          Some(ServerEvent.ImagesLoaded(req.requestId, List(sample("1.png"), sample("2.png")), matched = true))
        case Some(t) if t.contains("secret.png") =>
          Some(ServerEvent.ImagesLoaded(req.requestId, classified = List("secret.png"), matched = true))
        case _ => Some(ServerEvent.ImagesLoaded(req.requestId, matched = false))
    ): (imgs, _, _, reqs) =>
      assertEquals(imgs.pastedPaths("plain prose without extensions"), None)
      assertEquals(imgs.pastedPaths("a.png " + "x" * 5000), None)
      assertEquals(reqs.size, 0, "heuristic must avoid server round-trips for plain or oversized text")

      imgs.keep(List(sample("already.png")))
      assertEquals(imgs.room, 1)
      val overflow = imgs.pastedPaths("/tmp/two.png")
      assert(overflow.exists(_.left.exists(_.contains("2 dropped, 1 of 2 slots left"))), overflow)

      val classified = imgs.pastedPaths("/tmp/secret.png")
      assert(classified.exists(_.left.exists(_.contains("marked classified"))), classified)

  test("describe formats dimensions and B / KB / MB sizes cleanly"):
    assertEquals(StagedImages.describe(sample("a.png", 4, 3, 512)), "a.png (image/png, 4x3, 512 B)")
    assertEquals(StagedImages.describe(sample("b.png", 100, 50, 2048)), "b.png (image/png, 100x50, 2.0 KB)")
    assertEquals(StagedImages.describe(sample("c.png", 0, 0, 2 * 1024 * 1024)), "c.png (image/png, 2.0 MB)")
    assertEquals(StagedImages.describe(sample("d.png", 0, 0, 0)), "d.png (image/png)")

  test("keep caps retained images at max and attach reports overflow only once"):
    withStaged(max = 2)(req => Some(ServerEvent.ImagesLoaded(req.requestId, req.paths.map(sample(_))))):
      (imgs, _, screen, _) =>
        imgs.keep(List(sample("1.png"), sample("2.png"), sample("3.png")))
        assertEquals(imgs.staged.map(_.label), List("1.png", "2.png"))
        imgs.clear()
        imgs.attach(List("a.png", "b.png", "c.png", "d.png"))
        assertEquals(imgs.staged.map(_.label), List("a.png", "b.png"))
        assertEquals("At most 2 images".r.findAllIn(screen()).size, 1, screen())

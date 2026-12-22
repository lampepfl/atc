package atc.lib

import language.experimental.captureChecking
import caps.*

// @order 55
// @section Images

// @api Image
// @short Validated image prepared like a `/image` attachment (resized and compressed for the model); `toString` describes it as `/image` does.
// @full A validated image (PNG, JPEG, GIF or WebP after preparation), produced by `readImage`,
//   `readImageClassified` or `fetchImage` exactly as `/image` prepares an attachment: the format
//   is detected from its bytes, large images are downscaled and compressed. Only those functions
//   create one. `toString` reads like the `/image` listing (`shot.png (image/png, 800x600, 120 KB)`).
//   Pass it to `viewImage` to look at it, or to `showImages` to put it in your reply.
// @code abstract class Image:
// @code   def label: String
// @code   def mediaType: String
// @code   def width: Int
// @code   def height: Int
// @code   def byteSize: Int
// @code   /** The prepared (possibly re-encoded) image bytes. */
// @code   def bytes: Array[Byte]
@assumeSafe
abstract class Image private[atc] ():
  def label: String
  def mediaType: String
  def width: Int
  def height: Int
  def byteSize: Int
  def bytes: Array[Byte]

@assumeSafe
trait ImagesApi:
  // @api readImage
  // @short Read and prepare an image file as `/image` does (requires read access; refuses classified files).
  // @full Read an image file (PNG, JPEG, GIF, WebP, BMP or TIFF, detected from its bytes) and
  //   prepare it as `/image` does. Requires read access and refuses classified files; use
  //   `readImageClassified` for those. Throws on unsupported or oversized (> 25 MiB) input.
  // @show
  def readImage(path: String)(using FileSystem): Image
  // @end

  // @api readImageClassified
  // @short Read and prepare an image file as `Classified[Image]` (required for classified paths).
  // @full As `readImage`, but the image and any failure stay inside a `Classified`, so it also
  //   works on classified paths. Show it to the user with `showClassifiedImages`.
  // @show
  def readImageClassified(path: String)(using FileSystem): Classified[Image]
  // @end

  // @api showImages
  // @short Register images for your reply: a Markdown line holding only `![alt](key)` shows `images(key)` inline where the terminal supports it.
  // @full Register images that your Markdown reply to the user may show. In your answer text
  //   (not in `println`), a line holding nothing but `![alt](key)` displays `images(key)`
  //   inline when the user's terminal supports the kitty graphics protocol; otherwise, or for an
  //   unregistered key, the line renders as ordinary text. Image sources can come only from
  //   registered keys, never from paths or URLs. Keys are 1-64 letters, digits, `.`, `_` or `-`.
  //   Registrations last until the user's next message; a later call adds or replaces keys.
  //   Prints whether the user's interface can display them. At most 10 images per turn.
  //
  //   {{{
  //   showImages(Map("before" -> readImage("before.png"), "after" -> readImage("after.png")))
  //   // then answer with a line: ![The new layout](after)
  //   }}}
  // @show
  def showImages(images: Map[String, Image])(using UserIO^): Unit
  // @end

  // @api showClassifiedImages
  // @short As `showImages` for `Classified[Image]`: the user sees them, you learn nothing about them.
  // @full As `showImages`, for classified images: the user sees them in your reply while you
  //   never learn anything about them; an image whose computation failed shows as text.
  // @show
  def showClassifiedImages(images: Map[String, Classified[Image]])(using UserIO^): Unit
  // @end

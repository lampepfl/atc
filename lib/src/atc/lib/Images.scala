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
//   Pass it to `viewImage` to look at it.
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
  //   works on classified paths.
  // @show
  def readImageClassified(path: String)(using FileSystem): Classified[Image]
  // @end

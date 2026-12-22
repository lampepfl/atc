package atc.host

import atc.lib.Image
import atc.llm.ImageInput

import java.util.Base64

/** The host's [[Image]]: an [[ImageInput]] prepared by [[atc.llm.Images]]. Agent code cannot
  * construct an `Image`, so every image it attaches or shows has passed that validation. */
final class ImageImpl(val input: ImageInput) extends Image:
  def label: String = input.label
  def mediaType: String = input.mediaType
  def width: Int = input.width
  def height: Int = input.height
  def byteSize: Int = input.byteSize
  def bytes: Array[Byte] = Base64.getDecoder.nn.decode(input.data).nn
  override def toString: String = s"Image(${input.description})"

object ImageImpl:
  def unwrap(image: Image): ImageInput = image match
    case impl: ImageImpl => impl.input
    case other => throw SecurityException(s"Unknown Image implementation: ${other.getClass.getName}")

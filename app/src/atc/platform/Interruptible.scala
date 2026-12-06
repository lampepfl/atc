package atc.platform

/** `CharSequence` wrapper for regular-expression matching that throws `InterruptedException`
  * once its thread is interrupted. A pattern from the agent, from a config, or from a
  * `.gitignore` can take longer on adversarial input than any timeout, and matching runs in
  * host code that the sandbox's stop flag does not reach. The thread interrupt accompanying a
  * stop reaches it here because the JDK's matcher reads one character at a time. */
private[atc] final class Interruptible(text: CharSequence) extends CharSequence:
  private var reads = 0

  def length: Int = text.length

  def charAt(index: Int): Char =
    // Check on the first read (0) and every 1024th read thereafter so short-line
    // loops still observe interruption without paying the check on every character.
    if (reads & 0x3ff) == 0 && Thread.currentThread.nn.isInterrupted then
      throw InterruptedException("interrupted while matching a pattern")
    reads += 1
    text.charAt(index)

  def subSequence(start: Int, end: Int): CharSequence = Interruptible(text.subSequence(start, end).nn)

  override def toString: String = text.toString

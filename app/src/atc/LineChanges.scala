package atc

/** A line replacement with the unchanged edges factored out. File previews
  * show this single span. Skill approvals refine its middle into exact hunks. */
private[atc] final case class LineChanges(
  prefix: Vector[String],
  removed: Vector[String],
  added: Vector[String],
  suffix: Vector[String],
)

private[atc] object LineChanges:
  def between(before: String, after: String): LineChanges =
    val a = before.linesIterator.toVector
    val b = after.linesIterator.toVector
    val limit = a.size.min(b.size)
    var start = 0
    while start < limit && a(start) == b(start) do start += 1
    var end = 0
    while end < limit - start && a(a.size - 1 - end) == b(b.size - 1 - end) do end += 1
    LineChanges(a.take(start), a.slice(start, a.size - end), b.slice(start, b.size - end), a.takeRight(end))

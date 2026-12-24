package atc

/** Lower case that does not depend on the user's locale: in a Turkish one, `I` would become a
  * dotless `ı`. Split by platform because Scala Native has no `java.util.Locale`. */
object Letters:
  extension (text: String) def lowerCase: String = text.toLowerCase(java.util.Locale.ROOT)

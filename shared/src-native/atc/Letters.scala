package atc

/** Lower case that does not depend on the user's locale, as Scala Native's never does. */
object Letters:
  extension (text: String) def lowerCase: String = text.toLowerCase

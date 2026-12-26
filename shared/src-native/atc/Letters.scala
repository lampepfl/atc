package atc

/** Locale-independent lowercasing (Scala Native's `toLowerCase` is already locale-independent). */
object Letters:
  extension (text: String) def lowerCase: String = text.toLowerCase

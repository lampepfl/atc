package atc

/** Locale-independent lowercasing: avoids Turkish `I` -> `ı` conversions.
  * Split by platform because Scala Native does not provide `java.util.Locale`. */
object Letters:
  extension (text: String) def lowerCase: String = text.toLowerCase(java.util.Locale.ROOT)

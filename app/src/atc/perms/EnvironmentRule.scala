package atc.perms

import atc.platform.Platform
import java.util.Locale

/** Matching entries are cumulative constraints, not replacements. A narrowing layer cannot grant. */
final case class EnvironmentRule(name: String, values: List[String], granting: Boolean):
  def matches(variable: String): Boolean =
    def normalize(s: String) = if Platform.isWindows then s.toUpperCase(Locale.ROOT) else s
    GlobMatcher.matches(normalize(variable), normalize(name))

  def allows(value: String): Boolean = values.exists(GlobMatcher.matches(value, _))

object EnvironmentRule:
  def parse(name: String, value: ujson.Value, granting: Boolean): EnvironmentRule =
    def invalid(message: String): Nothing = throw IllegalArgumentException(s"env.$name: $message")
    if !name.matches("[A-Za-z_*][A-Za-z0-9_*]*") then invalid("invalid environment variable name pattern")
    val patterns = value match
      case ujson.Null => Nil
      case ujson.Str(pattern) => List(pattern)
      case a: ujson.Arr => a.value.toList.map(_.strOpt.getOrElse(invalid("value patterns must be strings")))
      case _ => invalid("expected a string, array of strings, or null")
    if patterns.exists(_.contains('\u0000')) then invalid("value patterns may not contain NUL")
    EnvironmentRule(name, patterns, granting)

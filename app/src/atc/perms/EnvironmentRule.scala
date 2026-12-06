package atc.perms

import atc.platform.Platform

import java.util.Locale

/** A pre-approval rule for child-process environment overrides: any variable whose
  * name matches `name` (case-insensitive on Windows) may be overridden to any value
  * matching one of `values` without an additional `NAME=value command` prompt. */
final case class EnvironmentRule(name: String, values: List[String]):
  def matches(variable: String): Boolean = EnvironmentRule.matchesName(variable, name)

  def allows(value: String): Boolean = values.exists(GlobMatcher.matches(value, _))

  def describe: String =
    val patterns = values.map(value => ujson.write(ujson.Str(value))).mkString(", ")
    s"$name ($patterns)"

object EnvironmentRule:
  /** Portable shell environment variable name (no wildcards). */
  private[atc] val ValidNameRe = "[A-Za-z_][A-Za-z0-9_]*".r
  /** Environment variable name glob pattern (`*` allowed in `env` / `denyEnv` rules). */
  private[atc] val ValidNamePatternRe = "[A-Za-z_*][A-Za-z0-9_*]*".r

  /** Whether `variable` matches the variable-name glob `pattern` (case-insensitive on Windows). */
  def matchesName(variable: String, pattern: String): Boolean =
    matchesName(variable, pattern, Platform.isWindows)

  private[atc] def matchesName(variable: String, pattern: String, ignoreCase: Boolean): Boolean =
    def normalize(s: String) = if ignoreCase then s.toUpperCase(Locale.ROOT) else s
    GlobMatcher.matches(normalize(variable), normalize(pattern))

  /** Validate a variable-name glob pattern (used by `env` keys and `denyEnv` entries). */
  def validateNamePattern(pattern: String, where: String): String =
    if !ValidNamePatternRe.matches(pattern) then
      throw IllegalArgumentException(s"$where: invalid environment variable name pattern '$pattern'")
    pattern

  def parse(name: String, value: ujson.Value): EnvironmentRule =
    def invalid(message: String): Nothing = throw IllegalArgumentException(s"env.$name: $message")
    validateNamePattern(name, s"env.$name")
    val patterns = value match
      case ujson.Str(pattern) => List(pattern)
      case a: ujson.Arr =>
        val items = a.value.toList.map(_.strOpt.getOrElse(invalid("value patterns must be strings")))
        if items.isEmpty then
          invalid("expected a string or non-empty array of strings; use denyEnv to forbid overrides")
        items
      case _ => invalid("expected a string or non-empty array of strings; use denyEnv to forbid overrides")
    if patterns.exists(_.contains('\u0000')) then invalid("value patterns may not contain NUL")
    EnvironmentRule(name, patterns)

  def describe(rules: List[EnvironmentRule]): String =
    rules.map(_.describe).distinct.mkString(", ")

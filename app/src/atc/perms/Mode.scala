package atc.perms

import java.util.Locale

/** The sandbox mode: which capabilities the REPL preamble hands to the agent
  * (type level, `ReplSession.preambleChunks`) and, as defense in depth, what the
  * policy lets through at run time. Ordered from least to most permissive. */
enum Mode(val label: String, val description: String):
  /** `io`, `fs`, and `mem` are read-only views: the agent can only read files and memories. */
  case ReadOnly extends Mode("read-only", "files and memories can only be read; no commands, no network")
  /** Full `io` grouping writable `fs`/`mem` and `ex`; the mode provides no `net`. */
  case Local extends Mode("local", "files and memories can be read and written, commands run; no network")
  /** Full `io` grouping `fs`, `mem`, `ex`, and `net`. */
  case Full extends Mode("full", "files, memories, commands and network")

  def allowsWrite: Boolean = this != ReadOnly
  def allowsExec: Boolean = this != ReadOnly
  def allowsNetwork: Boolean = this == Full
  def min(that: Mode): Mode = if ordinal <= that.ordinal then this else that
  /** One line naming the mode and what it allows, for the banner and `/mode`. */
  def describe: String = s"$label: $description"
  /** The next mode when cycling (Shift-Tab / `/mode` without an argument). */
  def next: Mode = Mode.fromOrdinal((ordinal + 1) % Mode.values.length)

object Mode:
  def parse(s: String): Mode = s.trim.toLowerCase(Locale.ROOT) match
    case "readonly" | "read-only" | "ro" | "read" => ReadOnly
    case "local" | "rw" => Local
    case "full" | "all" => Full
    case _ => throw IllegalArgumentException(s"Unknown mode '$s' (expected readonly|local|full)")

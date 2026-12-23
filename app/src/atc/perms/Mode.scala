package atc.perms

import java.util.Locale

/** The sandbox mode: which capabilities the REPL preamble hands to the agent
  * (type level, `ReplSession.preambleChunks`) and, as defense in depth, what the
  * policy lets through at run time. */
enum Mode(val label: String, val description: String):
  /** Writable files in a copy of the project and read-only memory. Changes reach the
    * project only when the user applies them. Listed first, so the menu shows it first; for
    * narrowing it sits between read-only and local (`Configuration.stricterMode`). */
  case Isolate
      extends Mode("isolate", "files and commands work on a copy of the project, applied with /apply; no network")
  /** `io` and `fs` are read-only views: the agent reads files and runs commands read-only. */
  case ReadOnly extends Mode("read-only", "files can only be read; commands run read-only; no network")
  /** Full `io` grouping writable `fs` and `ex`; the mode provides no `net`. */
  case Local extends Mode("local", "files can be read and written, commands run; no network")
  /** Full `io` grouping `fs`, `ex`, and `net`. */
  case Full extends Mode("full", "files, commands and network")

  def allowsWrite: Boolean = this != ReadOnly
  /** Whether the mode permits ordinary commands and command permission requests. */
  def allowsExec: Boolean = this != ReadOnly
  def min(that: Mode): Mode =
    if this == ReadOnly || that == ReadOnly then ReadOnly
    else if ordinal <= that.ordinal then this else that
  def allowsNetwork: Boolean = this == Full
  /** One line naming the mode and what it allows, for the banner and `/mode`. */
  def describe: String = s"$label: $description"
  /** The next mode when cycling (Shift-Tab, `/mode next`). Isolate mode, which
    * moves the session to a copy of the project, is left out: `/mode isolate` enters it. */
  def next: Mode = this match
    case Full | Isolate => ReadOnly
    case other => Mode.fromOrdinal(other.ordinal + 1)

object Mode:
  def parse(s: String): Mode = s.trim.toLowerCase(Locale.ROOT) match
    case "readonly" | "read-only" | "ro" | "read" => ReadOnly
    case "local" | "rw" => Local
    case "full" | "all" => Full
    case "isolate" | "isolated" => Isolate
    case other => throw IllegalArgumentException(s"Unknown mode '$other' (expected isolate|readonly|local|full)")

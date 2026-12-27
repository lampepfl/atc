package atc.lib

import language.experimental.captureChecking
import caps.*

// @order 80
// @section Monitors

// @api Schedule
// @short Monitor timing: first after `delayMs`, then `everyMs` (>= 1000) after each run ends, up to `maxRuns` (0 = unlimited).
// @code case class Schedule(everyMs: Long, delayMs: Long = 0, maxRuns: Int = 0)
@assumeSafe
case class Schedule(everyMs: Long, delayMs: Long = 0, maxRuns: Int = 0)
@assumeSafe
object Schedule

// @api MonitorInfo
// @short Running monitor metadata: number (`m1`, …), name, run count, and last failure if any.
// @code case class MonitorInfo(id: Int, name: String, runs: Int, lastError: Option[String])
@assumeSafe
case class MonitorInfo(id: Int, name: String, runs: Int, lastError: Option[String])
@assumeSafe
object MonitorInfo

// @api Monitor
// @short Single-method background callback (`send => ...`) run on a `Schedule`.
// @full What a monitor does on each of its runs: `run` gets `send`, which reports to you. A
//   monitor keeps its state in what `addMonitor`'s `create` made for it; being a
//   single-method trait, it can be written as a lambda `send => ...`.
// @code trait Monitor
@assumeSafe
trait Monitor:
  // @api Monitor.run
  // @show
  def run(send: String => Unit): Unit
  // @end

@assumeSafe
trait MonitorsApi:
  // @api addMonitor
  // @short Run a background monitor on `schedule` (`create` captures only `io`, keeps state internally, sends `[monitor mN "name"]` alerts; stop with `stopMonitor`).
  // @full Call `create` once to make a monitor, run it in the background on `schedule`, and
  //   return its number; each run calls the monitor's `run(send)`. Each `send(text)` reaches
  //   you as a message `[monitor mN "name"] text`: at your next step while you work, or in a
  //   new turn when you are idle. Send only what needs your attention, since each message
  //   costs a turn, and stop a monitor whose job is done with `stopMonitor`.
  //
  //   `create` may capture only `io` and what derives from it (`fs`, `mem`, `ex`, `net`), so neither
  //   it nor the monitor can print, ask, request permissions or use a capability from a
  //   `request*` block. What a monitor keeps across runs (a `var`, an array, a spawned
  //   process) is made inside `create`, and the monitor holds it; a `var` from outside cannot
  //   be captured. A monitor runs with the configured permissions and those the user granted
  //   for the session, so when it needs more, ask in a `request*` block first and have the
  //   user allow it for the session. `create` runs at once, in your snippet; a failed run is
  //   reported to you, and after three failed runs in a row the monitor stops. Monitors end
  //   with the REPL (`/reset`, a mode change, `/new`). At most eight run at once, and
  //   `everyMs` is at least 1000.
  //
  //   {{{
  //   val notes = addMonitor("notes", Schedule(everyMs = 5_000)) { () =>
  //     var last = read("notes.md")                 // kept across runs
  //     send =>
  //       val now = read("notes.md")
  //       if now != last then
  //         send(s"notes.md changed: ${now.linesIterator.size} lines now")
  //         last = now
  //   }
  //   // once it has done its job: stopMonitor(notes)
  //   }}}
  // @show
  def addMonitor(name: String, schedule: Schedule)(using user: UserIO^, io: IOCap)
                (create: () ->{io} Monitor^{fresh}): Int
  // @end

  // @api monitors
  // @short Currently running monitors.
  // @show
  def monitors(using UserIO): List[MonitorInfo]
  // @end

  // @api stopMonitor
  // @short Stop monitor `id` (interrupting any run in progress).
  // @show
  def stopMonitor(id: Int)(using UserIO^): Unit
  // @end

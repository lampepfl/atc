package atc.ui

/** Threads for what the UI does beside its main loop. */
private[atc] object Background:
  /** Start a daemon thread named `name`. */
  def start(name: String)(body: => Unit): Thread =
    val thread = Thread((() => body): Runnable, name)
    thread.setDaemon(true)
    thread.start()
    thread

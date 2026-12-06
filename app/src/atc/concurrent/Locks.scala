package atc.concurrent

import java.util.concurrent.locks.Lock

/** Zero-allocation `try`/`finally` helper for `java.util.concurrent.locks.Lock`
  * (preferred over `synchronized` so virtual threads on JDK 21–23 never pin carriers). */
private[atc] object Locks:
  extension (lock: Lock)
    inline def withLock[A](inline body: A): A =
      lock.lock()
      try body
      finally lock.unlock()

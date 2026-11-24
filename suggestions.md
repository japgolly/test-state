# Codebase Audit & Suggestions

A fresh, repository-wide audit of `test-state` covering `core`, `dom-zipper*`, `ext-*`, `util*`, `example-*`, `project/`, `bin/`, and `doc/`. Findings are numbered in priority order from critical bugs down to optimisations, cleanup, and test gaps.

---

## Critical Bugs

### 1. `ExecutionModel.scalaFuture.schedule` leaks uncaught `ec.execute` exceptions in `TimerTask.run()`, hanging the `Future` and killing the global `futureTimer`
- **Location:** `core/shared/src/main/scala/teststate/typeclass/ExecutionModel.scala:90, 109-134`
- **Current Code:**
```scala
  private[this] lazy val futureTimer = new Timer(true)
...
      override def schedule[A](task: => F[A], startAt: Instant) = {
        val promise = Promise[A]()
        def runTask(): Unit =
          ec.execute(new Runnable {
            override def run(): Unit = {
              try promise.completeWith(task) catch {
                case t: Throwable => promise.failure(t)
              }
              ()
            }
          })
        val delayMs = startAt.toEpochMilli - System.currentTimeMillis()
        if (delayMs <= 0)
          try runTask() catch {
            case t: Throwable => promise.failure(t)
          }
        else {
          val timerTask = new TimerTask {
            override def run(): Unit = runTask()
          }
          try futureTimer.schedule(timerTask, delayMs) catch {
            case t: Throwable => promise.failure(t)
          }
        }
        promise.future
      }
```
- **Issue:** When `delayMs > 0`, `timerTask.run()` invokes `runTask()` without catching exceptions thrown by `ec.execute(...)` (unlike the `delayMs <= 0` branch on line 122). If `ec.execute` throws (e.g., `RejectedExecutionException` on a shut-down thread pool or a custom `ExecutionContext`), `promise` never completes (the `Future` hangs forever) **and** the uncaught exception terminates the JVM-wide `futureTimer` thread permanently, causing every subsequent delayed `schedule` call in the JVM to fail with `IllegalStateException: Timer already cancelled`. Additionally, if a synchronous `ExecutionContext` completes `promise` and then throws, `promise.failure(t)` throws `IllegalStateException: Promise already completed`.
- **Proposed Change:** Move the `try`/`catch` inside `runTask()` and use `promise.tryFailure(t)` in all catch blocks:
```scala
        def runTask(): Unit =
          try ec.execute(new Runnable {
            override def run(): Unit = {
              try promise.completeWith(task) catch {
                case t: Throwable =>
                  promise.tryFailure(t)
                  ()
              }
              ()
            }
          }) catch {
            case t: Throwable =>
              promise.tryFailure(t)
              ()
          }
        val delayMs = startAt.toEpochMilli - System.currentTimeMillis()
        if (delayMs <= 0)
          runTask()
        else {
          val timerTask = new TimerTask {
            override def run(): Unit = runTask()
          }
          try futureTimer.schedule(timerTask, delayMs) catch {
            case t: Throwable =>
              promise.tryFailure(t)
              ()
          }
        }
        promise.future
```

---

### 2. `MultiBrowser.openTab()` acquires `browser.mutex` while holding `outerMutex`, causing global stalls and AB-BA deadlocks
- **Location:** `ext-selenium/src/main/scala/teststate/selenium/MultiBrowser.scala:99-106, 112-156` and `ext-selenium/src/main/scala/teststate/selenium/Tab.scala:148-178`
- **Current Code:**
```scala
// MultiBrowser.scala:99-106
      private def createTabWithoutLocking(browserIndex: Int): Tab[D] = {
        val browser  = instances(browserIndex)
        var tab      = null: Tab[D]
        tab          = browser.multiTab.openTab().afterClosed(removeTab(browser.driver, tab))
        val browser2 = browser.copy(tabs = browser.tabs :+ tab)
        instances    = instances.updated(browserIndex, browser2)
        tab
      }

// Tab.scala:174-178 (same pattern in aroundFirstUse/aroundEachUse/beforeClose/afterClose)
      override def afterClosed(callback: => Unit): this.type =
        mutex {
          afterClosed = afterClosed >> callback
          this
        }
```
- **Issue:** `createTabWithoutLocking` runs inside `outerMutex { ... }` and calls `.afterClosed(...)` on the newly created `Tab`, which acquires `browser.mutex`:
  1. **Cross-browser head-of-line blocking:** While browser `B` is busy inside `tab.use(...)`, `tab.useM(...)`, `onNewDriverWithTempTab(...)`, or `closeRoot()`, any `mb.openTab()` routed to `B` blocks on `B.mutex` while holding `outerMutex`, stalling `openTab()`, `removeTab()`, `close()`, `closeManagedTabs()`, `closeRoot()`, and callback registration across all other browsers.
  2. **AB-BA deadlock:** If code holding `B.mutex` (e.g., inside `tab.use(...)` or `onNewDriverWithTempTab(...)`) calls any `MultiBrowser` method acquiring `outerMutex` concurrently with another thread calling `mb.openTab()` routed to `B`, the two threads deadlock (`B.mutex -> outerMutex` vs `outerMutex -> B.mutex`).
  3. **Thread-pool starvation:** With `useM` on a bounded `ExecutionContext`, `openTab()` threads blocked on `B.mutex` while holding `outerMutex` can starve the async continuation that releases `B.mutex`. Similarly, `MultiTab.openTabTo(url)` calls `.beforeFirstUse(_.get(url))`, unnecessarily blocking on `browser.mutex`.
- **Proposed Change:**
  1. In `Tab.scala`, guard per-tab mutable state (`tab`, `closed`, `onFirstUse`, `onEachUse`, `beforeClose`, `afterClose`, `afterClosed`) with a dedicated leaf lock `private val stateLock = new AnyRef` instead of the shared browser `mutex` in `aroundFirstUse`, `aroundEachUse`, `beforeClose`, `afterClose`, and `afterClosed`. Inside `prepareWithoutLocking()` and `closeTab()` (which hold `browser.mutex`), acquire `stateLock` only briefly for field reads/writes — never while calling `tabSupport` or user callbacks. Lock ordering becomes strictly `{outerMutex, browser.mutex} -> tab.stateLock`.
  2. To preserve the ordering guarantee that `onNewTab` on another tab routed to a browser still running `onNewDriverWithTempTab` runs strictly *after* `onNewDriverWithTempTab` completes, store `setupDone: CountDownLatch` (nullable; allocated only when `onNewDriverT ne doNothing1`) on `MultiBrowser.Browser`, count it down in `setup`'s `finally`, and call `if (setupDone ne null) setupDone.await()` after releasing `outerMutex` and before invoking `onNewTabFn(tab)`.

---

### 3. `Retry.Policy.fixedIntervalWithTimeout` busy-spins / infinite-loops when `now == deadline`, and its `overOnce` branch is unreachable via `retryFnI`
- **Location:** `core/shared/src/main/scala/teststate/run/Retry.scala:42-53, 103-125`
- **Current Code:**
```scala
    def fixedIntervalWithTimeout(intervalMs: Long, timeoutMs: Long): Policy =
      apply { (ctx, now) =>
        val deadline = ctx.firstFailure.plusMillis(timeoutMs)
        if (now.isAfter(deadline)) {
          // Because retries are scheduled they aren't guaranteed to execute on time
          // It isn't uncommon with high concurrency to see one attempt then a huuuuugue delay due to
          // thread contention, then finally we arrive here and see that now+interval > deadline
          // Before giving up, we should try once *at* the deadline.
          if (ctx.lastFailure.isBefore(deadline))
            Some(now)
          else
            None
        } else
          Some {
            val t = ctx.lastFailure.plusMillis(intervalMs)
            if (t.isAfter(deadline))
              deadline
            else if (t.isBefore(now))
              now
            else
              t
          }
      }
```
- **Issue:**
  1. When `now == deadline`, `now.isAfter(deadline)` is `false`, so the `else` branch returns `Some(deadline)`. `EM.schedule(..., deadline)` computes `delayMs <= 0` and retries immediately. With a controlled/virtual clock (or `timeoutMs == 0` with a non-advancing clock) this **infinite-loops**; on Scala.js (1 ms `js.Date.now()` resolution) or when a final attempt at `deadline` fails within the same millisecond, it **busy-spins** until the clock ticks to `deadline + 1ms`.
  2. In `retryFnI` (lines 42–45), `retryCtx2.lastFailure` is always `now2` (the exact `Instant` passed as `now`), so `ctx.lastFailure.isBefore(deadline)` inside `if (now.isAfter(deadline))` is unreachable during actual `retryFnI` execution (only exercised by `RetryTest` manually passing `ctx.lastFailure < now`).
- **Proposed Change:** Change `if (now.isAfter(deadline))` on line 106 to `if (!now.isBefore(deadline))`:
```scala
        val deadline = ctx.firstFailure.plusMillis(timeoutMs)
        if (!now.isBefore(deadline)) {
          if (ctx.lastFailure.isBefore(deadline))
            Some(now)
          else
            None
        } else
          Some {
            val t = ctx.lastFailure.plusMillis(intervalMs)
            if (t.isAfter(deadline))
              deadline
            else if (t.isBefore(now))
              now
            else
              t
          }
```
  (Preserves all 6 existing `RetryTest.policy.timeout` cases while terminating cleanly whenever `ctx.lastFailure == now == deadline`, including `timeoutMs <= 0`.)

---

### 4. `DomZipper.EditableSel` (`editables01`/`0n`/`1n`) unconditionally throws `SelectorParseException` on `DomZipperJsoup` and `FastDomZipperSelenium`
- **Location:** `dom-zipper/shared/src/main/scala/teststate/domzipper/DomZipper.scala:169-171, 239-243`
- **Current Code:**
```scala
  final def editables01 = collect01(EditableSel)
  final def editables0n = collect0n(EditableSel)
  final def editables1n = collect1n(EditableSel)
...
  /** A CSS selector that finds any currently editable DOM. */
  val EditableSel: String =
    List("input", "textarea", "select")
      .map(_ + ":not(:disabled)") // :not(:read-only) | Firefox errors out when :read-only is used
      .mkString(",")
```
- **Issue:** Jsoup's `QueryParser` (verified in Jsoup 1.24.1) does **not** support the `:disabled` pseudo-class. Because `editables01`/`editables0n`/`editables1n` are `final` and unconditionally pass `EditableSel`, calling any of them on `DomZipperJsoup` or `FastDomZipperSelenium` (whose fast backend is Jsoup) unconditionally throws `org.jsoup.select.Selector$SelectorParseException`, even under `failToOption`/`failToEither`.
- **Proposed Change:** Use the standard attribute selector `:not([disabled])`, which works uniformly across Jsoup, CSS3, Sizzle, JSDOM, Chrome, and Firefox without fast/slow desync:
```scala
  /** A CSS selector that finds any currently editable DOM. */
  val EditableSel: String =
    List("input", "textarea", "select")
      .map(_ + ":not([disabled])") // :not(:read-only) | Firefox errors out when :read-only is used
      .mkString(",")
```

---

## High-Severity Bugs

### 5. `Mutex.monadic` reenters a thread-owned lock across threads (deadlocking), allows foreign `unlock()`, and crashes on `Duration.Inf`
- **Location:** `ext-selenium/src/main/scala/teststate/selenium/Mutex.scala:34-55, 62-77`
- **Current Code:**
```scala
  private def tryLock(wait: Duration, ownerIfAcquired: Thread): Boolean =
    if (tryReenter())
      true
    else if (semaphore.tryAcquire(wait.toMillis, TimeUnit.MILLISECONDS)) {
      onAcquired(ownerIfAcquired)
      true
    } else
      false

  def unlock(): Unit = synchronized {
    if (holds == 0 || ((owner ne null) && (owner ne Thread.currentThread())))
      throw new IllegalMonitorStateException()
    if (holds == 1) {
      owner = null
      holds = 0
      semaphore.release()
    } else
      holds -= 1
  }
...
  def monadic[M[_], A](ma: => M[A], wait: Duration, retry: Duration)
                      (implicit EM: ExecutionModel[M]): M[A] = {
    def unlockM: M[Unit] = EM.point(unlock())
    val retryStep: M[Unit Or A] = EM.pure(Left(()))

    EM.tailrec[Unit, A](()) { _ =>
      EM.flatten(
        EM.point {
          if (tryLock(wait, null))
            EM.map[A, Unit Or A](EM.doFinally(ma, unlockM))(Right(_))
          else
            EM.flatMap(EM.now)(now => EM.schedule(retryStep, now.plusMillis(retry.toMillis)))
        }
      )
    }
  }
```
- **Issue:**
  1. **Reentrant cross-thread deadlock:** If thread `T1` holds `mutex.lock()` (`owner = T1, holds = 1`) and `monadic` executes `EM.point { tryLock(wait, null) }` on `T1` (e.g. `ExecutionContext.parasitic`, `cats.effect.IO`, or any `ExecutionModel` whose `point` runs synchronously on the calling thread), `tryReenter()` increments `holds` to `2` while leaving `owner = T1`. When `ma` completes on another thread `T2`, `unlockM` calls `unlock()` on `T2` and throws `IllegalMonitorStateException`, leaving `holds = 2`. When `T1` later unlocks, `holds` only drops to `1` and `semaphore.release()` is never called — permanent deadlock.
  2. **Unprotected foreign `unlock()`:** When `monadic` acquires the semaphore freshly, `owner = null` allows any unrelated thread calling `mutex.unlock()` to silently release `monadic`'s lock instead of throwing `IllegalMonitorStateException`.
  3. **Non-finite / sub-ms `Duration`:** `tryLock(Duration.Inf)` and `monadic(..., Duration.Inf, ...)` throw `IllegalArgumentException: Cannot convert infinite duration to milliseconds` because `wait.toMillis` is called unconditionally. Sub-millisecond durations silently truncate to `0`.
- **Proposed Change:** Change `private var owner: Thread = null` to `private var owner: AnyRef = null`. Synchronous `lock()` / `tryLock(wait)` / `unlock()` use `Thread.currentThread()`. In `monadic`, fast-path `if (EM eq ExecutionModel.Immediate) apply(ma)` (preserving same-thread reentrancy for `Id`), and for async `ExecutionModel`s acquire directly from the semaphore using a fresh per-acquisition `token = new AnyRef` (without calling `tryReenter()`) and release via `unlockOwner(token)`. Handle `!wait.isFinite` and use nanosecond precision (`toNanos`):
```scala
  private def tryAcquireSemaphore(wait: Duration): Boolean =
    if (!wait.isFinite) {
      if (wait eq Duration.Inf) { semaphore.acquire(); true } else false
    } else if (wait <= Duration.Zero)
      semaphore.tryAcquire()
    else
      semaphore.tryAcquire(wait.toNanos, TimeUnit.NANOSECONDS)

  private def tryLockToken(wait: Duration, token: AnyRef): Boolean =
    if (tryAcquireSemaphore(wait)) {
      onAcquired(token)
      true
    } else
      false

  private def unlockOwner(expectedOwner: AnyRef): Unit = synchronized {
    if (holds == 0 || (owner ne expectedOwner))
      throw new IllegalMonitorStateException()
    if (holds == 1) {
      owner = null
      holds = 0
      semaphore.release()
    } else
      holds -= 1
  }

  def unlock(): Unit = unlockOwner(Thread.currentThread())

  def monadic[M[_], A](ma: => M[A], wait: Duration, retry: Duration)
                      (implicit EM: ExecutionModel[M]): M[A] =
    if (EM eq ExecutionModel.Immediate)
      apply(ma)
    else {
      val retryStep: M[Unit Or A] = EM.pure(Left(()))
      val retryNanos = if (retry.isFinite && retry > Duration.Zero) retry.toNanos else 0L

      EM.tailrec[Unit, A](()) { _ =>
        EM.flatten(
          EM.point {
            val token = new AnyRef
            if (tryLockToken(wait, token))
              EM.map[A, Unit Or A](EM.doFinally(ma, EM.point(unlockOwner(token))))(Right(_))
            else
              EM.flatMap(EM.now)(now => EM.schedule(retryStep, now.plusNanos(retryNanos)))
          }
        )
      }
    }
```

---

### 6. `Tab.closeTab()` skips `closeActive()` or permanently drops `afterClosed` (leaking tabs in `MultiBrowser`) when callbacks or close fail
- **Location:** `ext-selenium/src/main/scala/teststate/selenium/Tab.scala:116-154`
- **Current Code:**
```scala
      override def closeTab(): Boolean = {
        // Close the tab with lock held
        val callback = mutex {
          val affect = !closed
          if (affect) {
            implicit def d: D = driver
            for (t <- tab) {
              if (beforeClose ne doNothing1) {
                tabSupport.activate(t)
                beforeClose(d)
              }
              tabSupport.activate(t)
              tabSupport.closeActive()
            }
            closed = true
            tab = None
            afterClose(d)
            afterClosed
          } else
            null
        }

        // Run the afterClosed callback without the browser lock
        if (callback eq null)
          false
        else {
          if (callback ne doNothing0)
            callback()
          true
        }
      }
```
- **Issue:**
  1. If `afterClose(d)` throws (line 132), `closed` is already `true` and `tab = None`, yet `afterClosed` is never returned or executed. Any subsequent `closeTab()` sees `closed == true` and returns `false`, so `afterClosed` (`MultiBrowser.removeTab`) is permanently lost and `MultiBrowser.instances` leaks the closed tab forever.
  2. If `beforeClose(d)` throws (line 125), `tabSupport.closeActive()` is skipped (leaking the open browser tab), along with `closed = true`, `afterClose`, and `afterClosed`.
  3. If `tabSupport.activate(t)` or `tabSupport.closeActive()` throws (e.g., `NoSuchWindowException` if closed externally), `closed` remains `false`, `tab` stays `Some(t)`, and `afterClosed` never runs.
  4. Minor edge case (line 150): `aroundFirstUse` checks `if (tab.isDefined)` but not `|| closed`, so registering a `*FirstUse` callback on a closed tab silently succeeds instead of throwing.
- **Proposed Change:** Accumulate `NonFatal` exceptions via `addSuppressed`, always attempt `closeActive()` even if `beforeClose` throws, always set `closed = true; tab = None` in `finally`, always execute `afterClose` and (outside `mutex`) `afterClosed`, and rethrow the primary exception if any occurred. Also check `if (tab.isDefined || closed)` in `aroundFirstUse`.

---

### 7. `MultiBrowser.par`, `close(quit = false)`, and `closeManagedTabs()` abort early on first exception, leaking browsers, tabs, and OS processes
- **Location:** `ext-selenium/src/main/scala/teststate/selenium/MultiBrowser.scala:184-229`
- **Current Code:**
```scala
      override def close(quit: Boolean = true): Unit =
        if (quit)
          foreachBrowser(true)(b => b.mutex(b.driver.quit()))
        else
          foreachBrowser(true) { b =>
            b.tabs.foreach(_.closeTab())
            b.closeRoot()
          }

      override def closeManagedTabs(): Unit =
        foreachBrowser(false)(_.tabs.foreach(_.closeTab()))
...
      private def par[A](as: Vector[A])(f: A => Unit): Unit = {
        as.length match {
          case 0 => ()
          case 1 => f(as.head)
          case n =>
            val threadPool = Executors.newFixedThreadPool(n)
            try {
              implicit val ec = ExecutionContext.fromExecutorService(threadPool)
              try {
                val fs = Future.traverse(as)(b => Future(f(b)))
                Await.result(fs, Duration.Inf)
                ()
              } finally
                ec.shutdown()
            } finally
              threadPool.shutdown()
        }
      }
```
- **Issue:**
  1. **`par` abandons in-flight browser closes:** With `n >= 2`, `Future.traverse` fails immediately when the first browser throws, so `Await.result` throws without waiting for the other `n - 1` browsers to finish `driver.quit()`. In `onShutdownClose()` / `onShutdownCloseRoot()`, the shutdown hook exits early while other browsers are still quitting, leaving orphan browser/driver processes. (The nested `ec.shutdown()` is also redundant with `threadPool.shutdown()`.)
  2. **`close(quit = false)` and `closeManagedTabs()` abort mid-browser:** If `tab1.closeTab()` throws, remaining tabs in `b.tabs` and `b.closeRoot()` are skipped. Because `close(quit = false)` passed `clear = true`, `instances` is now empty and subsequent `close()` calls cannot clean up the leaked browser.
- **Proposed Change:** Collect `NonFatal` exceptions via `addSuppressed` across all tabs/root-closes, and wrap each `Future` task in `scala.util.Try` inside `par` so `Future.traverse` always waits for all browsers before rethrowing:
```scala
      private def runAll[A](as: Iterable[A])(f: A => Unit): Unit = {
        var err: Throwable = null
        as.foreach { a =>
          try f(a)
          catch {
            case NonFatal(e) =>
              if (err eq null) err = e else if (err ne e) err.addSuppressed(e)
          }
        }
        if (err ne null) throw err
      }

      override def close(quit: Boolean = true): Unit =
        if (quit)
          foreachBrowser(true)(b => b.mutex(b.driver.quit()))
        else
          foreachBrowser(true) { b =>
            var err: Throwable = null
            try runAll(b.tabs)(t => { t.closeTab(); () })
            catch { case NonFatal(e) => err = e }
            try b.closeRoot()
            catch { case NonFatal(e) => if (err eq null) err = e else if (err ne e) err.addSuppressed(e) }
            if (err ne null) throw err
          }

      override def closeManagedTabs(): Unit =
        foreachBrowser(false)(b => runAll(b.tabs)(t => { t.closeTab(); () }))

      private def par[A](as: Vector[A])(f: A => Unit): Unit =
        as.length match {
          case 0 => ()
          case 1 => f(as.head)
          case n =>
            val threadPool = Executors.newFixedThreadPool(n)
            try {
              implicit val ec: ExecutionContext = ExecutionContext.fromExecutorService(threadPool)
              val fs = Future.traverse(as)(b => Future(scala.util.Try(f(b))))
              val results = Await.result(fs, Duration.Inf)
              var err: Throwable = null
              results.foreach {
                case scala.util.Success(_) => ()
                case scala.util.Failure(e) =>
                  if (err eq null) err = e else if (err ne e) err.addSuppressed(e)
              }
              if (err ne null) throw err
            } finally
              threadPool.shutdown()
        }
```

---

### 8. `Sack.sackInstanceConditionalR` fails to guard `Sack.CoProduct` and `Left(NamedError)`, breaking `.when`/`.unless`/`.skip` on `dsl.fail` and all `choose*` combinators
- **Location:** `core/shared/src/main/scala/teststate/data/Sack.scala:78-79` and `core/shared/src/main/scala/teststate/core/CoreExports.scala:26-31`
- **Current Code:**
```scala
// Sack.scala:78-79
  implicit def sackInstanceConditionalR[A, B, I](implicit c: Conditional[B, I]): Conditional[Sack[A, B], I] =
    Conditional((s, f) => s.rmap(c.when(_, f)))
```
- **Issue:** `Sack.rmap` maps `CoProduct(n, p)` to `CoProduct(n, p(_) rmap f)`, and `Conditional.conditionalRight` leaves `Left(NamedError)` unchanged. Thus `p(i)` is never guarded by `f(i)`:
  1. `dsl.fail("Should skip")("boom").skip` (implemented via `chooseActionAttempt`) still executes and **fails with `"boom"`** instead of skipping.
  2. `dsl.chooseAction("Pick")(ros => click(ros.obs.head)).when(_.obs.nonEmpty)` still executes `p(ros)` when `obs` is empty, throwing `NoSuchElementException`.
  3. `dsl.chooseAction("Empty")(_ => dsl.emptyAction).skip` runs `p(ros)` -> `Sack.empty` -> `Progress.prepareNext` line 111 emits **`Result.Pass`** instead of `Result.Skip`.
  4. `dsl.chooseInvariant` / `choosePoint` / `chooseAround` / `choose*Attempt` + `.when(false)` / `.skip` still executes `p(os)`, throwing or failing on `Left(err)`.
  5. `chooseAction("Pick")(_ => a1 >> a2).when(cond)` applies `cond` separately to `a1` and `a2` instead of once before choosing.
- **Proposed Change:** Add a helper on `Sack` (mirroring `NamedOps.scala:43-52`):
```scala
  def conditionalE[A, B, E](c: Conditional[B, A],
                            onSkip: NameFn[A] => Sack[A, NamedError[Failure[E]] Or B])
                           : Conditional[Sack[A, NamedError[Failure[E]] Or B], A] =
    Conditional { (s, f) =>
      def go(s: Sack[A, NamedError[Failure[E]] Or B]): Sack[A, NamedError[Failure[E]] Or B] =
        s match {
          case v @ Value(Left(ne)) =>
            val nf = NameFn.const(ne.name)
            CoProduct(nf, a => if (f(a)) v else onSkip(nf))
          case Value(Right(b))     => Value(Right(c.when(b, f)))
          case Product(ss)         => if (ss.isEmpty) empty else Product(ss.map(go))
          case CoProduct(n, p)     => CoProduct(n, a => if (f(a)) p(a) else onSkip(n))
        }
      go(s)
    }
```
  Then provide higher-priority `Conditional` instances in `CoreExports` (shadowing `Sack.sackInstanceConditionalR`, matching `checksInstanceDisplay`):
  - `Actions[F, R, O, S, E]` with `onSkip = n => Sack.Value(Right(Action.Outer(n, Action.Single.skip, Sack.empty)))` (must **not** return `Sack.empty`, because `Progress.prepareNext` treats an empty `CoProduct` result as `Result.Pass`).
  - `Points[O, S, E]` with `onSkip = n => Sack.Value(Right(Point(n, _ => Skipped)))`.
  - `Invariants[O, S, E]` with `onSkip = n => Sack.Value(Right(Invariant.Point(Point(n, _ => Skipped))))`.
  - `Arounds[O, S, E]` with `onSkip = _ => Sack.empty` (or a `Skipped` `Around.Point`).

---

### 9. `Action.SubTest` ignores `.when`/`.unless`/`.skip` for pre-conditions, sub-invariants, and post-conditions (and re-evaluates `when` per child action)
- **Location:** `core/shared/src/main/scala/teststate/core/Action.scala:93-94, 122-127` and `core/shared/src/main/scala/teststate/run/Runner.scala:733-745`
- **Current Code:**
```scala
// Action.scala:93-94, 122-127
  final case class SubTest[F[_], R, O, S, E](action    : Actions[F, R, O, S, E],
                                             invariants: Invariants[O, S, E]) extends Inner[F, R, O, S, E]
...
  implicit def actionInnerInstanceConditional[F[_], R, O, S, E]: Conditional[Inner[F, R, O, S, E], ROS[R, O, S]] =
    Conditional((m, f) => m match {
      case a: Single [F, R, O, S, E] => a.copy(run = a.run when f)
      case a: Group  [F, R, O, S, E] => a.copy(cond = a.cond |+| Group.Cond.when(f))
      case a: SubTest[F, R, O, S, E] => a.copy(action = a.action when f)
    })
```
- **Issue:** Applying `.skip` or `.when(cond)` to a `SubTest` (`plan.asAction("sub")`) only pushes `when(f)` onto `a.action` instead of guarding the `SubTest` itself:
  1. When `cond` is `false` (or `.skip`), `Runner` still runs `Outer.check` pre-conditions, initial `subInvariants`, and `Outer.check` post-conditions. If any fail, the skipped `SubTest` **fails**; if they pass, it reports `✓` (Pass) instead of `-` (Skip) and increments `stats.performedChecks`.
  2. When `cond` is initially `true`, `f` is re-evaluated before every inner action inside the subtest (inconsistent with `Group`), so an inner state change making `f` false skips the remaining steps mid-subtest.
- **Proposed Change:** Add `cond: Group.Cond[R, O, S, E] = Group.Cond.always` to `Action.SubTest`, transform `cond` in `ActionOps`'s `mapR`/`mapOS`/`mapE`/`pmapR`/`pmapO` on `SubTest`, combine `cond` in `actionInnerInstanceConditional` (outer-first; see #10), and evaluate `attempt.attempt(cond.permit(p.ros))` in `Runner.scala:733` identically to `Action.Group` (lines 716–730) before running pre-checks, `subtest`, or post-checks.

---

### 10. `Action.actionInnerInstanceConditional` orders `Group` conditions inner-before-outer, causing `group.pmapR(f).when(guard)` and `group.pmapR(f).skip` to fail instead of skipping
- **Location:** `core/shared/src/main/scala/teststate/core/Action.scala:122-127`
- **Current Code:**
```scala
  implicit def actionInnerInstanceConditional[F[_], R, O, S, E]: Conditional[Inner[F, R, O, S, E], ROS[R, O, S]] =
    Conditional((m, f) => m match {
      case a: Single [F, R, O, S, E] => a.copy(run = a.run when f)
      case a: Group  [F, R, O, S, E] => a.copy(cond = a.cond |+| Group.Cond.when(f))
      case a: SubTest[F, R, O, S, E] => a.copy(action = a.action when f)
    })
```
- **Issue:** On `Single`, `Point`, and `DeltaA`, `x.when(c1).when(c2)` checks the outer guard `c2` first (guarding `c1` and any prior `pmapR`/`pmapO`). On `Group` (including `.group(...)`, `.times(n)`, and multi-action `+>`), `a.cond |+| Group.Cond.when(f)` runs the **inner** `a.cond` first:
  - `a.times(2).pmapR[Top](expectNum).when(_.state.t == Type.Num)` fails on `Type.Txt` with `"Expected Num, got Txt."` instead of skipping.
  - `a.times(2).pmapR[Top](_ => Left("err")).skip` fails with `"err"` instead of skipping.
  - `(a1 >> a2).group("G").when(_ => sys.error("boom")).skip` throws instead of skipping.
- **Proposed Change:** Change line 125 to `Group.Cond.when(f) |+| a.cond` (and use the same outer-first order for `SubTest` in #9). Update `RunnerTest.scala:275-294` (`groupConditionShortCircuit`) to place the short-circuiting `.when(_ => false)` guard second/outer (while `ActionTest.groupCond.shortCircuit` continues verifying `Cond.|+|` left-to-right short-circuiting directly).

---

### 11. `ActionOps.addCheck` on `CoProduct` (`chooseAction`) and 1-element `Product` distributes checks onto each individual inner action and drops checks on empty choices
- **Location:** `core/shared/src/main/scala/teststate/core/ActionOps.scala:399-405`
- **Current Code:**
```scala
        override def addCheck[F[_], R, O, S, E](x: Actions[F, R, O, S, E])(c: Arounds[O, S, E]) =
          x match {
            case Product(ss) if ss.length != 1 =>
              _group(_anonGroupName(ss), ss).addCheck(c).lift
            case _ =>
              x.rmap(_ map (_ addCheck c))
          }
```
- **Issue:**
  1. For `dsl.chooseAction("Do both")(_ => a1 >> a2) +> check`, `case _` calls `x.rmap(_ map (_ addCheck c))`, pushing `check` onto **every leaf action** inside `p(ros)`: post-checks run prematurely after `a1`, pre-checks run again before `a2`, and delta checks assert on `a1` and `a2` separately instead of around the chosen sequence.
  2. For `dsl.chooseAction("Maybe")(_ => dsl.emptyAction) +> check`, `Sack.empty.rmap(...)` returns `Sack.empty`, silently dropping `check` (inconsistent with `dsl.emptyAction +> check`, which wraps in `"0 actions."` and executes `check`).
  3. A 1-element `Product(Vector(CoProduct(...)))` or `Product(Vector(Product(Vector(a1, a2))))` also bypasses line 401 and hits the same `rmap` bug.
- **Proposed Change:**
```scala
        override def addCheck[F[_], R, O, S, E](x: Actions[F, R, O, S, E])(c: Arounds[O, S, E]) =
          x match {
            case Value(v) =>
              Value(v map (_ addCheck c))
            case CoProduct(nf, p) =>
              CoProduct(nf, ros => addCheck(p(ros))(c))
            case Product(ss) =>
              if (ss.length == 1)
                addCheck(ss.head)(c)
              else
                _group(_anonGroupName(ss), ss).addCheck(c).lift
          }
```

---

### 12. `Runner.observeAndTestWithRetry` uses `Retry.Scope.PostAction` instead of `PostConditions` for `Action.Single`, and nests `observeWithRetry` causing `(k+1)²` multiplicative retries
- **Location:** `core/shared/src/main/scala/teststate/run/Runner.scala:686-690, 835-855`
- **Current Code:**
```scala
  private def observeAndTestWithRetry(refFn: () => R, test: Test,
                                      nextStateFn: O => E Or S, postChecks: ROS => HH)
                                      : F[(String, FE) Or (ROS, HH)] = {

    def withoutRetry: F[(String, FE) Or (ROS, HH)] = {
      val ref = refFn()
      EM.map(observeWithRetry(test, ref)) {
        case Right(obs) =>
          attempt.attempt(nextStateFn(obs)) match {
            case Right(Right(state)) =>
              val ros = ROS(ref, obs, state)
              Right((ros, postChecks(ros)))
            case Right(Left(e)) => Left((UpdateState, Failure NoCause e))
            case Left(fe) => Left((UpdateState, fe))
          }
        case Left(e) => Left((Observation, e))
      }
    }

    withRetryF(Retry.Scope.PostAction, withoutRetry)(obsAndTestFailed)
  }
```
- **Issue:**
  1. **Wrong `Retry.Scope`:** `Action.Group` (line 713) and `Action.SubTest` (line 738) retry post-conditions under `Retry.Scope.PostConditions`, whereas `Action.Single` runs `postChecks(ros)` inside `observeAndTestWithRetry` under `Retry.Scope.PostAction`. `Retry.Scope.PostConditions` is never invoked for `Action.Single`.
  2. **Multiplicative retries:** `withoutRetry` calls `observeWithRetry` (up to `k` retries under `Observation`) inside `withRetryF(PostAction, withoutRetry)(obsAndTestFailed)`, where `obsAndTestFailed(Left((Observation, _)))` is `true`. Under `fixedIntervalAndAttempts(interval, k)`, a failing post-action observer executes `(k + 1)²` times (e.g., `k = 3` -> 16 attempts / 15 retries instead of 4 attempts / 3 retries); under `fixedIntervalWithTimeout`, it waits ~2× timeout.
  3. **Inconsistent error retention:** If `Action.Single` post-conditions fail on attempt 1 and re-observation fails on retry, `withRetryF` overwrites the post-condition failure with the observation error (inconsistent with `retryPostChecks` line 545).
- **Proposed Change:** Split `observeAndTestWithRetry` into non-multiplicative phases:
  1. Initial post-action observation via `observeWithRetry` (`Retry.Scope.Observation`). Return `Left((Observation, e))` directly on failure without re-retrying under `PostAction`.
  2. Evaluate `nextStateFn(obs)`. On failure, retry `(reObserveNoRetry + nextStateFn)` under `Retry.Scope.PostAction`.
  3. Once `Right(ros)` succeeds, run `postChecks(ros)`. If `hh.retry` is `true`, retry `(reObserveNoRetry + nextStateFn + postChecks)` under `Retry.Scope.PostConditions` via `_withRetryFI`, keeping `last` if re-observation or `nextStateFn` fails during post-condition retries (matching `retryPostChecks`).

---

### 13. Uncaught `refFn()` exceptions crash `Runner` (losing `Report`/`History`), and `refFnWithRetry` blocks via `ExecutionModel.Immediate` even for async `Future` and Scala.js
- **Location:** `core/shared/src/main/scala/teststate/run/Runner.scala:349-356, 665-669, 780-783, 839-841`
- **Current Code:**
```scala
// Runner.scala:349-356
      val refFnWithRetry: () => R =
        () => retryPolicy.unsafeRetryOnException(Retry.Scope.Reference, refFn(), {
          stats.retries += 1
          refFn()
        })

      val ref = refFnWithRetry()
```
- **Issue:**
  1. `unsafeRetryOnException` rethrows `f.theCause` when retries exhaust (or immediately under `Retry.Policy.never`), and none of the 4 `refFn()` call sites (`run`, `reObserve`, `runInvariantsOnRetry`, `observeAndTestWithRetry`) catch exceptions. If a `withRefByName` or `withLazyRef` throws mid-test, the exception escapes `Runner.run` / fails the `Future`, losing the entire `Report`, prior `History`, `ErrorHandler[E]`, and `Stats`.
  2. `unsafeRetryOnException` hardcodes `ExecutionModel.Immediate`. On JVM `Future`, retries block the `ExecutionContext` worker thread via `Thread.sleep` instead of using `EM.schedule`. On Scala.js, `Platform.threadSleep` is a no-op, turning `fixedIntervalWithTimeout` into a synchronous CPU busy-loop freezing the JS event loop and burning through `fixedIntervalAndAttempts` with zero delay.
- **Proposed Change:** Replace `refFnWithRetry: () => R` with an effectful `refWithRetry: () => F[FE Or R]` using `withRetry[FE Or R](Retry.Scope.Reference, () => attempt.attempt(refFn()))(_.isLeft)` (honoring `EM.schedule` and `ErrorHandler[E]`), and wrap `refFn()` with `attempt.attempt(refFn())` in `reObserve` / `runInvariantsOnRetry` / `observeAndTestWithRetry` so failures are reported cleanly in `History` rather than crashing `Runner`.

---

### 14. `Dsl.FocusOption`'s `assert`, `equal`, and `equalBy` omit `Display[Option[A]]`, silently ignoring all `Display[A]` instances
- **Location:** `core/shared/src/main/scala/teststate/dsl/Dsl.scala:350-351, 367-371`
- **Current Code:**
```scala
    @inline def assert(expect: Option[A])(implicit eq: Equal[Option[A]], f: DisplayFailure[Option[A], E]): Points =
      assert.equal(expect)(eq, f)

    final class AssertOps(positive: Boolean) {
      ...
      def equal(expect: Option[A])(implicit eq: Equal[Option[A]], f: DisplayFailure[Option[A], E]): Points =
        value.assertB(positive).equal(expect)

      def equalBy(expect: OS => Option[A])(implicit eq: Equal[Option[A]], f: DisplayFailure[Option[A], E]): Points =
        value.assertB(positive).equalBy(expect)
```
- **Issue:** `FocusOption[A]` does not take an implicit `Display[A]`, and `assert`, `equal`, and `equalBy` do not accept an implicit `Display[Option[A]]`. Calling `value` on lines 368 and 371 resolves `Display[Option[A]]` at definition time using `testStateDisplayOption(Display.testStateDisplayByToString[A])`, silently ignoring built-in `Display[String]`, `Display[Char]`, `Display[Name]`, and all user-defined `Display[A]`/`Display[Option[A]]` instances:
  - `dsl.focus("Title").option(_.obs: Option[String]).assert.equal(Some("hello")).display` produces `"Title should be Some(hello)."` instead of `"Title should be Some(\"hello\")."`.
- **Proposed Change:** Thread `implicit s: Display[Option[A]]` through `assert`, `equal`, and `equalBy` into `value(s)`:
```scala
    @inline def assert(expect: Option[A])(implicit eq: Equal[Option[A]], f: DisplayFailure[Option[A], E], s: Display[Option[A]]): Points =
      assert.equal(expect)(eq, f, s)
...
      def equal(expect: Option[A])(implicit eq: Equal[Option[A]], f: DisplayFailure[Option[A], E], s: Display[Option[A]]): Points =
        value(s).assertB(positive).equal(expect)

      def equalBy(expect: OS => Option[A])(implicit eq: Equal[Option[A]], f: DisplayFailure[Option[A], E], s: Display[Option[A]]): Points =
        value(s).assertB(positive).equalBy(expect)
```

---

### 15. `NameUtils.collChangeFn` evaluates `expectDel`/`expectAdd` on `before` while `FocusColl.AssertOps.elemChangesBy` evaluates them on `after`
- **Location:** `core/shared/src/main/scala/teststate/dsl/NameUtils.scala:42-59` and `core/shared/src/main/scala/teststate/dsl/Dsl.scala:526-538`
- **Current Code:**
```scala
// NameUtils.scala:48-52
    case None    => subjectShouldVerb(focusName, pos, s"$verb: <?>")
    case Some(BeforeAfter(i, _)) =>
      Name.now {
        val del = expectDel(i)
        val add = expectAdd(i)

// Dsl.scala:528-537
        around(
          NameFn(NameUtils.collChangeFn(focusName, positive, "change", del, add)))(
          os => focusFn(os).iterator.toVector)(
          (os, b) =>
            d(ElemChanges.Args(
              before    = b,
              after     = focusFn(os),
              expectDel = del(os),
              expectAdd = add(os)
            )).map(ev))
```
- **Issue:** In `around(...)(before)((os, b) => ...)`, `os` is the **after** `OS` (`ros2`), so `elemChangesBy` evaluates `del(after)` and `add(after)`. Meanwhile, `NameUtils.collChangeFn` matches `BeforeAfter(i, _)` and evaluates `expectDel(before)` and `expectAdd(before)`. Whenever `obs` or `state` changes during the action, the report step name contradicts the actual assertion (e.g., verifying `+3` and passing while reporting `Items shouldn't change.`).
- **Proposed Change:** Change `NameUtils.scala:49` from `case Some(BeforeAfter(i, _)) =>` to `case Some(BeforeAfter(_, i)) =>` so the step name uses `after`, matching `elemChangesBy`'s runtime check.

---

### 16. `DomZipper.selectedOption` ignores `isCapable(Selected)` (breaking `.slowOnly()`), and `DomZipperBase.selectedOption` wrongly runs the first-option fallback on live backends and ignores `size > 1` / `disabled` on static backends
- **Location:** `dom-zipper/shared/src/main/scala/teststate/domzipper/DomZipper.scala:189-210`, `dom-zipper/shared/src/main/scala/teststate/domzipper/DomZipperBase.scala:115-129`, and `dom-zipper/shared/src/main/scala/teststate/domzipper/DomZippersFastAndSlow.scala:121-125`
- **Current Code:**
```scala
// DomZipper.scala:189-192
  def selectedOption: F[DomCollection[Self, F, Option, Dom, A]] =
    tagName.toUpperCase match {
      case "SELECT" =>
        val c = collect01("option[selected]")

// DomZipperBase.scala:115-129
  override def selectedOption: F[DomCollection[Self, F, Option, Dom, A]] =
    tagName.toUpperCase match {
      case "SELECT" =>
        val sel = if (isCapable(DomZipper.Capability.Selected)) "option:checked" else "option[selected]"
        val results = runCssQuery(sel)
        val selected =
          if (results.isEmpty && getAttribute("multiple").isEmpty) {
            val all = runCssQuery("option")
            if (all.nonEmpty) Vector(all.head) else Vector.empty
          } else
            results
        F pass newDomCollection(sel, selected, F.C01)
      case x =>
        F fail enrichErr(s"<$x> is not a <SELECT>")
    }
```
- **Issue:**
  1. `DomZippersFastAndSlow` extends `DomZipperBase.Store` (which extends `DomZipper`, not `DomZipperBase`). Calling `FastDomZipperSelenium.html(driver).slowOnly()` puts `DomZipperSeleniumF` (`isCapable(Selected) == true`) in `fast`, so `DomZippersFastAndSlow.selectedOption` hits `super.selectedOption` -> `DomZipper.selectedOption`, which hardcodes `"option[selected]"` and reads the stale HTML attribute instead of live selection!
  2. When `isCapable(Selected)` is `true` (`DomZipperJs`, `DomZipperSelenium`), the browser's `"option:checked"` selector already implements HTML's default selection of the first non-disabled option. `"option:checked"` returns empty only when genuinely nothing is selected (e.g., `selectedIndex = -1`, `<select size="3">`, `<select multiple>`, or all options `disabled`). Running the fallback in `DomZipperBase.selectedOption` falsely reports the first option as selected **and** costs 2 wasted WebDriver round-trips in Selenium.
  3. When `isCapable(Selected)` is `false` (`DomZipperJsoup`), HTML5 specifies no default selection when `size > 1`, and skips disabled options (`option:not([disabled])`).
- **Proposed Change:** In both `DomZipper.selectedOption` and `DomZipperBase.selectedOption`, return `F pass collect01("option:checked")` directly when `isCapable(DomZipper.Capability.Selected)` is `true`; otherwise query `"option[selected]"` and only fall back to the first `"option:not([disabled])"` when `results.isEmpty && getAttribute("multiple").isEmpty && getAttribute("size").forall(_.toIntOption.forall(_ <= 1))`.

---

### 17. `DomZippersFastAndSlow.selectedOption` silently returns `None` on fast/slow desync, wastes allocations, and re-queries Selenium on `.dom()`
- **Location:** `dom-zipper/shared/src/main/scala/teststate/domzipper/DomZippersFastAndSlow.scala:126-147`
- **Current Code:**
```scala
        else {
          val optionsBoth = collect0n("option")
          F.flatMap(slow()) { s =>
            F.flatMap(s.selectedOption) { selCol =>
              F.map(selCol.zippers) { selOpt =>
                val idx = selOpt match {
                  case Some(sel) =>
                    val allSlow = s.collect0n("option").rawResults
                    allSlow.indexWhere(_.extract == sel.extract)
                  case None =>
                    -1
                }
                new DomCollection[({ type L[X[_], Y] = DomZippersFastAndSlow[X, Dom, Y] })#L, F, Option, Dom, A](
                  enrichErr  = optionsBoth.enrichErr,
                  rawResults = if (idx >= 0 && optionsBoth.rawResults.isDefinedAt(idx)) Vector(optionsBoth.rawResults(idx)) else Vector.empty,
                  filterFn   = None,
                  C          = F.C01
                )
              }
            }
          }
        }
```
- **Issue:**
  1. **Silent wrong result on desync:** When `slow` returns `Some(sel)` (an option IS selected), if `idx < 0` (DOM changed between `s.selectedOption` and `s.collect0n("option")`, or `DomZippersFastAndSlow(fast, selenium)` was constructed directly with `SD = () => WebElement` where function `==` is always `false`) or `!optionsBoth.rawResults.isDefinedAt(idx)` (e.g., an option was dynamically added and selected), line 140 silently returns `Vector.empty` (`None`) instead of failing with an inconsistency error (contrast `cmap` lines 55–58).
  2. **Wasted allocations:** `val optionsBoth = collect0n("option")` eagerly queries `fast` and wraps all `N` options in `FastAndSlow` + `DomZippersFastAndSlow` + lazy slow thunks only to keep at most 1.
  3. **Redundant WebDriver round-trip:** Discards the already-resolved `sel: Slow` and uses `optionsBoth.rawResults(idx)`, whose lazy `colS` triggers a second `s.collect0n("option")` WebDriver query if `.dom()` is called on the returned option.
- **Proposed Change:** Query `fast.collect0n("option")` only in the `Some(sel)` branch, fail with an explicit inconsistency error when `idx < 0 || !fastCol.rawResults.isDefinedAt(idx)`, and pair `fastCol.rawResults(idx)` directly with `() => F.pass(sel)`:
```scala
        else
          F.flatMap(slow()) { s =>
            F.flatMap(s.selectedOption) { selCol =>
              F.flatMap(selCol.zippers) {
                case Some(sel) =>
                  val allSlow = s.collect0n("option").rawResults
                  val idx = allSlow.indexWhere(_.extract == sel.extract)
                  val fastCol = fast.collect0n("option")
                  if (idx >= 0 && fastCol.rawResults.isDefinedAt(idx)) {
                    val pair = FastAndSlow[F, FastF, FX, FD, SlowF, SX, SD](fastCol.rawResults(idx), () => F.pass(sel), isCapableFn).toDomZipper(peek)
                    F.pass(new DomCollection[({ type L[X[_], Y] = DomZippersFastAndSlow[X, Dom, Y] })#L, F, Option, Dom, A](
                      enrichErr  = fastCol.enrichErr,
                      rawResults = Vector(pair),
                      filterFn   = None,
                      C          = F.C01
                    ))
                  } else
                    F.fail(enrichErr(s"Inconsistency detected: selected option not found in fast DOM (index $idx, fast has ${fastCol.rawResults.length} options)."))
                case None =>
                  F.pass(new DomCollection[({ type L[X[_], Y] = DomZippersFastAndSlow[X, Dom, Y] })#L, F, Option, Dom, A](
                    enrichErr  = e => enrichErr(s"Query failed: [option:checked]. $e"),
                    rawResults = Vector.empty,
                    filterFn   = None,
                    C          = F.C01
                  ))
              }
            }
          }
```

---

### 18. `DomCollection.map` evaluates `f` on all `rawResults` before `Container` validates cardinality
- **Location:** `dom-zipper/shared/src/main/scala/teststate/domzipper/DomZipper.scala:288-295`
- **Current Code:**
```scala
    def map[B](f: Z[F, A] => B): F[C[B]] =
      if (filterFn.isEmpty)
        prevCheck match {
          case None    => C(enrichErr, rawResults.map(f))
          case Some(p) => F.flatMap(p())(_ => C(enrichErr, rawResults.map(f)))
        }
      else
        F.flatMap(validateRaw)(_ => C(enrichErr, result.map(f)))
```
- **Issue:** When `filterFn.isEmpty` and `rawResults` violates `C`'s cardinality (e.g., `collect01("option").map(f)` matching 2+ elements), `rawResults.map(f)` executes `f` on every element *before* `C(enrichErr, ...)` checks length:
  1. If `f` throws (e.g., `_.innerText.toInt` or `_.apply(...)` on a `Throw` zipper), it crashes with an uncaught exception (even under `failToOption`/`failToEither`) and masks the real `Expected [0,1] results, not N.` error.
  2. If `f` triggers WebDriver calls (`_.value`, `_.checked`, `_.dom()`), it executes `N` wasted round-trips before discarding the results and failing.
  3. `Container.map` (line 390) is already implemented on all three containers (`Container01`, `Container0N`, `Container1N`) yet currently unused.
- **Proposed Change:** Delegate through `zippers` and `C.map` (matching `traverse` on line 301–302):
```scala
    def map[B](f: Z[F, A] => B): F[C[B]] =
      F.map(zippers)(C.map(_)(f))
```

---

### 19. `DomZipperJsoupF.value` never fails on non-value elements (`orFail` is dead code) and returns `""` on `<select>`
- **Location:** `dom-zipper-jsoup/src/main/scala/teststate/domzipper/jsoup/DomZipperJsoupF.scala:108-109`
- **Current Code:**
```scala
  override def value: F[String] =
    Option(dom.underlying.`val`()) orFail enrichErr(s".value failed on <${dom.getTagName}>.")
```
- **Issue:** In Jsoup, `Element.val()` returns `text()` for `<textarea>` and `attr("value")` for all other tags, and `Node.attr(key)` returns `""` (never `null`) when absent. Consequently:
  1. `Option(dom.underlying.`val`())` is always `Some(...)`; `orFail enrichErr(...)` is dead code.
  2. `$("form").failToEither.value` and `$("div").failToEither.value` silently return `Right("")`, whereas both `DomZipperJs` and `DomZipperSelenium` fail with `Left(".value failed on ...")`.
  3. On `<select><option value="saab" selected>Saab</option></select>`, `DomZipperJsoup.value` returns `""`, whereas both `DomZipperJs` and `DomZipperSelenium` return `"saab"`.
- **Proposed Change:**
```scala
  override def value: F[String] =
    dom.getTagName.toLowerCase match {
      case "textarea" =>
        F.pass(dom.underlying.text())
      case "input" | "button" =>
        F.pass(dom.underlying.attr("value"))
      case "option" =>
        F.pass(dom.attr("value").getOrElse(dom.innerText))
      case "select" =>
        F.map(selectedOption)(col =>
          col.headOption.fold("")(o => o.getAttribute("value").getOrElse(o.innerText)))
      case _ =>
        dom.attr("value") orFail enrichErr(s".value failed on <${dom.getTagName}>.")
    }
```

---

### 20. `DomZipperJsF.value` throws `ClassCastException` on elements with numeric `.value` (`<li>`, `<progress>`, `<meter>`)
- **Location:** `dom-zipper/js/src/main/scala/teststate/domzipper/DomZipperJsF.scala:131-132`
- **Current Code:**
```scala
  override def value: F[String] =
    dynamicMethod[String](_.value).map(_.toString) orFail enrichErr(s".value failed on $dom.")
```
- **Issue:** Passing `[String]` instead of `[Any]` to `dynamicMethod` causes Scala.js to insert a runtime `asInstanceOf[String]` check before `.map(_.toString)`. On standard HTML elements whose DOM `.value` property is a JS number (`<li>`, `<progress>`, `<meter>`), Scala.js throws `ClassCastException: 0 is not an instance of java.lang.String`, even under `failToOption`/`failToEither`. (Compare `dynamicString` on line 142, which correctly uses `dynamicMethod[Any]`.)
- **Proposed Change:**
```scala
  override def value: F[String] =
    dynamicMethod[Any](_.value).map(_.toString) orFail enrichErr(s".value failed on $dom.")
```

---

### 21. `ExtNyaya.genActions` and `genActionsBy` completely ignore `Settings.seed` (and `genActionsBy` omits `[idx/total]` from `CoProduct` names)
- **Location:** `ext-nyaya/shared/src/main/scala/teststate/ExtNyaya.scala:20-45`
- **Current Code:**
```scala
    def genActionsBy(name: ActionName)(g: ROS => Gen[Actions])(implicit s: Settings): Actions = {
      val total = s.sampleSize.value
      (1 to total)
        .iterator
        .map { idx =>
          dsl.chooseAction(name) { ros =>
            g(ros)
              .samples(s.genSize)
              .next()
              .groupIfMultipleByLen(_.toString + " generated actions.")
              .nameMod(n => s"[$idx/$total] ${n.value}")
          }
        }
        .combine
        .group(name)
    }
...
  def genActions[F[_], R, O, S, E](g: Gen[Actions[F, R, O, S, E]])(name: NameFn[ROS[R, O, S]])(implicit s: Settings): Actions[F, R, O, S, E] =
    g.samples(s.genSize)
      .take(s.sampleSize.value)
      .map(_.groupIfMultipleByLen(_.toString + " generated actions."))
      .zipWithIndex
      .map(x => x._1.nameMod(n => s"[${x._2 + 1}/${s.sampleSize.value}] ${n.value}"))
      .combine
      .group(name)
```
- **Issue:** Both methods call `.samples(s.genSize)`, which always creates a fresh unseeded `GenCtx` and ignores `s.seed: Option[Long]`, making seeded runs non-reproducible. Additionally, `genActionsBy` allocates a throwaway infinite `Iterator` per step (`samples(...).next()`) instead of calling `run(ctx)`, and omits `[$idx/$total]` from the `CoProduct` name used by `.nameTree`/`.toReport`/empty generated actions.
- **Proposed Change:** Seed `GenCtx` from `s.seed` (pre-deriving deterministic per-step seeds for `genActionsBy` so the returned `Actions` remains pure, repeatable, and thread-safe) and include `[$idx/$total]` in `stepName`:
```scala
  private def newGenCtx(s: Settings): GenCtx = {
    val ctx = GenCtx(s.genSize, ThreadNumber(0))
    s.seed.foreach(ctx.setSeed)
    ctx
  }

  // In DslNyayaOps.genActionsBy:
  def genActionsBy(name: ActionName)(g: ROS => Gen[Actions])(implicit s: Settings): Actions = {
    val total = s.sampleSize.value
    val stepSeeds: Array[Long] = s.seed match {
      case Some(seed) =>
        val base = GenCtx(s.genSize, ThreadNumber(0))
        base.setSeed(seed)
        Array.fill(math.max(0, total))(base.rnd.nextLong())
      case None => null
    }
    (1 to total)
      .iterator
      .map { idx =>
        val stepName = name.map(n => s"[$idx/$total] ${n.value}")
        dsl.chooseAction(stepName) { ros =>
          val ctx = GenCtx(s.genSize, ThreadNumber(0))
          if (stepSeeds ne null) ctx.setSeed(stepSeeds(idx - 1))
          g(ros)
            .run(ctx)
            .groupIfMultipleByLen(_.toString + " generated actions.")
            .nameMod(n => s"[$idx/$total] ${n.value}")
        }
      }
      .combine
      .group(name)
  }

  // In ExtNyaya.genActions:
  def genActions[F[_], R, O, S, E](g: Gen[Actions[F, R, O, S, E]])(name: NameFn[ROS[R, O, S]])(implicit s: Settings): Actions[F, R, O, S, E] =
    g.samplesUsing(newGenCtx(s))
      .take(s.sampleSize.value)
      .map(_.groupIfMultipleByLen(_.toString + " generated actions."))
      .zipWithIndex
      .map(x => x._1.nameMod(n => s"[${x._2 + 1}/${s.sampleSize.value}] ${n.value}"))
      .combine
      .group(name)
```

---

## Medium-Severity Bugs, Defects, Build, Scripts & Docs

### 22. `Runner` stores mutable `stats` in an instance `var`, causing a data race if a lazy `F[Report[E]]` is executed concurrently
- **Location:** `core/shared/src/main/scala/teststate/run/Runner.scala:252-256, 342-347`
- **Current Code:**
```scala
  def run[F[_], R, O, S, E](test: Test[F, R, O, S, E])
                           (initialState: S, refFn: () => R, callbacks: Option[RunCallbacks[F, R, O, S, E]]): F[Report[E]] = {
    val runner = new Runner[F, R, O, S, E](test.retryPolicy, callbacks)(test.executionModel, test.attempt)
    runner.run(test)(initialState, refFn)
  }
...
  private implicit var stats: Stats.Mutable = _

  def run(test: Test)(initialState: S, refFn: () => R): F[Report[E]] =
    EM flatten EM.point {
      stats = new Stats.Mutable
      stats.startTimer()
```
- **Issue:** `Runner.run` constructs a single `Runner` instance outside `EM.point`. If a caller uses a lazy/reusable `F` (e.g., `cats.effect.IO` or `Thunk`) and runs the returned `F[Report[E]]` concurrently on two fibers/threads, both executions share and overwrite `runner.stats`, corrupting counts and timings.
- **Proposed Change:** Remove `private implicit var stats: Stats.Mutable = _` from `Runner`; allocate `implicit val stats = new Stats.Mutable` locally inside `EM.point { ... }` (or instantiate a private per-run helper inside `EM.point`) and thread `stats` implicitly to the private helpers.

---

### 23. `Runner.postChecks` retries until policy exhaustion when an `Around.Delta` check already failed in `before`
- **Location:** `core/shared/src/main/scala/teststate/run/Runner.scala:242-247, 413-428, 478-522`
- **Current Code:**
```scala
  final case class PostCheckResults[+A](post: History[A], invariants: History[A]) {
    def retry: Boolean =
      post.failed || invariants.failed
    def both: History[A] =
      post ++ invariants
  }
```
- **Issue:** When `d.before(p.ros)` throws or returns `Failed(e)` (e.g., via `pmapO`), `HalfCheck.before` is permanently `Failed(fe)`. In `postChecks`, `c.before.flatMap(...)` always returns `Failed(fe)` regardless of `ros2`, yet `PostCheckResults.retry` returns `true` and burns through the entire retry policy (e.g., waiting an entire timeout) on an unrecoverable failure.
- **Proposed Change:** Track `val hasPermanentFailure = hcsA.exists(_.before.isInstanceOf[Failed[_]]) || hcsI.exists(_.before.isInstanceOf[Failed[_]])` (or add a `retryable: Boolean = true` field/flag to `PostCheckResults` where `def retry = retryable && (post.failed || invariants.failed)`) so retries stop immediately when a `before` half-check already failed.

---

### 24. `ActionOps.modS` (`updateState*`) silently drops the state update when the last action in a `Product` or `Group` is skipped (and uses `em.point` instead of `em.pure`)
- **Location:** `core/shared/src/main/scala/teststate/core/ActionOps.scala:278-287, 367-386`
- **Current Code:**
```scala
        override def modS[F[_], R, O, S, E](actions: Actions[F, R, O, S, E])(name: Option[String], f: O => S => E Or S)(implicit em: ExecutionModel[F]) =
          actions match {
            case Value(v)         => Value(v.map(_.modS(name, f)))
            case CoProduct(nf, p) => CoProduct(nf, ros => p(ros).modS(name, f))
            case Product(ss) =>
              if (ss.isEmpty)
                name match {
                  case Some(n) =>
                    val inner = Action.Single[F, R, O, S, E] { ros =>
                      val s0 = ros.state
                      Some(() => em.point(Right((o: O) => f(o)(s0))))
                    }
                    val action = Action.liftInner(inner)(n)
                    Product(Vector.empty :+ action)
                  case None =>
                    Sack.empty
                }
              else
                Product(ss.init :+ ss.last.modS(name, f))
          }
```
- **Issue:**
  1. For `(a1 >> a2.when(_ => false)).updateState(_ + 1)` or `(a1 >> a2.skip).group("G").updateState(_ + 1)`, `modS` attaches the update exclusively to `ss.last` (`a2`). Because `a2` is skipped (`None`), `None.map(...)` is `None`, so the state update is silently dropped even though `a1` executed and passed.
  2. Line 377 uses `em.point(...)` instead of `em.pure(...)` (contrast `Action.Single.empty` line 31), scheduling an unnecessary `Future` task just to return a pure function.
- **Proposed Change:** Change line 377 from `em.point` to `em.pure`. For `Product(ss)` with `ss.length > 1` and `Group`, either support a post-group state update on `Action.Group` (applied by `Runner` if any child passed, before post-checks/invariants, preserving existing report formatting with no extra step) or append an explicit state-update step when `ss.last` may be skipped.

---

### 25. `PointOps.beforeAndAfter` duplicates `CoProduct` evaluation and produces duplicate errors/checks
- **Location:** `core/shared/src/main/scala/teststate/core/PointOps.scala:19-20`
- **Current Code:**
```scala
    def beforeAndAfter: Arounds[O, S, E] =
      Sack.append(before, after)
```
- **Issue:** When `p` is a `Sack.CoProduct` (e.g., `choosePoint` / `choosePointAttempt`), `Sack.append(before, after)` creates two independent `CoProduct` nodes. `UnpackChecks.arounds` evaluates `p(ros)` twice before the action and twice after (4× total). If `p(ros)` fails or throws, two distinct `NamedError` instances are created and—because `UniqueListBuilder` deduplicates by `eq`—the same error is reported twice and double-counted in `stats.performedChecks`.
- **Proposed Change:** Traverse the `Sack` once so each `CoProduct` is evaluated once per phase:
```scala
    def beforeAndAfter: Arounds[O, S, E] = {
      def go(s: Points[O, S, E]): Arounds[O, S, E] =
        s match {
          case Sack.Value(Right(pt)) =>
            Sack.Product(Vector(
              Sack.Value(Right(Around.Point(pt, Before))),
              Sack.Value(Right(Around.Point(pt, After))),
            ))
          case v @ Sack.Value(Left(_)) => v
          case Sack.Product(ss)        => if (ss.isEmpty) Sack.empty else Sack.Product(ss map go)
          case Sack.CoProduct(n, f)    => Sack.CoProduct(n, os => go(f(os)))
        }
      go(p)
    }
```

---

### 26. `ActionOps.times` on `CoProduct` (`chooseAction`) drops the `[i/n]` prefix from chosen action names (and `Value(Left(ne)).times(0)` still fails)
- **Location:** `core/shared/src/main/scala/teststate/core/ActionOps.scala:388-397`
- **Current Code:**
```scala
        override def times[F[_], R, O, S, E](actions: Actions[F, R, O, S, E])(n: Int) =
          actions match {
            case Value(v)         => Value(v map (_ times n))
            case CoProduct(nf, p) => _times(n, nf, f => CoProduct(nf map f, p)).lift
            case Product(ss)      =>
              if (ss.length == 1)
                ss.head times n
              else
                _group(_anonGroupName(ss), ss).times(n).lift
          }
```
- **Issue:**
  1. Line 391 only modifies `nf`, not the actions returned by `p`. Because `Progress.prepareNext` discards `nf` when `p(ros)` is non-empty, `dsl.chooseAction("Pick")(_ => doX).times(3)` reports `DoX`, `DoX`, `DoX` instead of `[1/3] DoX`, `[2/3] DoX`, `[3/3] DoX`.
  2. Line 390 leaves `Value(Left(ne)).times(0)` as `Value(Left(ne))`, so repeating it `0` times still fails (inconsistent with `Outer.times(0)` and `CoProduct.times(0)`).
- **Proposed Change:**
```scala
        override def times[F[_], R, O, S, E](actions: Actions[F, R, O, S, E])(n: Int) =
          actions match {
            case Value(Right(o))  => Value(Right(o times n))
            case Value(Left(ne))  => if (n == 0) _times(0, NameFn.const(ne.name), _ => Sack.empty).lift else actions
            case CoProduct(nf, _) => _times(n, nf, f => actions.nameMod(f)).lift
            case Product(ss)      =>
              if (ss.length == 1)
                ss.head times n
              else
                _group(_anonGroupName(ss), ss).times(n).lift
          }
```

---

### 27. `Runner.runPreChecks` mislabels `chooseInvariant` errors as `"Pre-conditions"` and allocates unnecessary builders
- **Location:** `core/shared/src/main/scala/teststate/run/Runner.scala:389-405`
- **Current Code:**
```scala
      val checksPreI = UnpackChecks.invariants(invariants, p.ros)
      val checksPreA = UnpackChecks.arounds(arounds, p.ros)
      val checksPre = PreCheck(checksPreA, checksPreI)
      val bI = History.newBuilder[E](stats)
      val bA = History.newBuilder[E](stats)
      checksPreA.errors foreach bA.addNE
      checksPreI.errors foreach bI.addNE
      bA.addEach(checksPreA.befores)(_.name)(p.ros.some, _.test(p.ros).noCause)
      bI.addEach(checksPreI.befores)(_.name)(p.ros.some, _.test(p.ros).noCause)
      val pre = PreCheck(bA.group(PreName), bI.group(PreName))
      (pre, checksPre)
```
- **Issue:**
  1. Line 399 calls `bI.group(PreName)` instead of `bI.group(InvariantsName)`. If a `chooseInvariant` fails during pre-check unpacking alongside passing pre-conditions in `arounds`, the report displays two sibling `"Pre-conditions"` blocks and mislabels the invariant error as `"Pre-conditions"`.
  2. Line 398 (`bI.addEach(checksPreI.befores)...`) is dead work because `UnpackChecks.invariants` always returns `Nil` for `befores`.
  3. Two `History.Builder`s (and their `VectorBuilder`s) are allocated per action even when there are no errors or `befores`.
- **Proposed Change:** Only allocate `bA` when `checksPreA.errors.nonEmpty || checksPreA.befores.nonEmpty`, only allocate `bI` when `checksPreI.errors.nonEmpty` (grouping with `InvariantsName`), and remove line 398.

---

### 28. `Runner.foreachSackE` ignores the test's `ErrorHandler[E]` when evaluating a throwing `CoProduct`'s `NameFn`
- **Location:** `core/shared/src/main/scala/teststate/run/Runner.scala:47-65`
- **Current Code:**
```scala
  final def foreachSack[I, A](sack: Sack[I, A])(i: I)(err: (Name, Throwable) => Unit)(f: A => Unit): Boolean = {
    var coproductFound = false
    def go(s: Sack[I, A]): Unit =
      s match {
        case Sack.Value(a)        => f(a)
        case Sack.Product(ss)     => ss foreach go
        case Sack.CoProduct(n, p) =>
          coproductFound = true
          ErrorHandler.id.attempt(p(i)) match {
            case Right(s) => go(s)
            case Left(e)  => err(ErrorHandler.byToString.name(n, Some(i)), e.failure)
          }
      }
    go(sack)
    coproductFound
  }

  def foreachSackE[A, B, E](s: SackE[A, B, E])(a: A)(f: NamedError[Failure[E]] Or B => Unit)(implicit r: ErrorHandler[E]) =
    foreachSack(s)(a)((n, t) => f(Left(NamedError(n, r(t)))))(f)
```
- **Issue:** Line 57 hardcodes `ErrorHandler.byToString.name(n, Some(i))`, ignoring `r: ErrorHandler[E]` passed to `foreachSackE` (inconsistent with `Progress.prepareNext` line 117 and `History.Builder.add1` line 122).
- **Proposed Change:** Extract a private helper `foreachSackWithNameFn[I, A](sack: Sack[I, A])(i: I)(err: (NameFn[I], Throwable) => Unit)(f: A => Unit): Boolean`, have `foreachSack` delegate with `ErrorHandler.byToString.name(n, Some(i))`, and have `foreachSackE` delegate with `r.name(n, Some(a))`.

---

### 29. `Runner.subtest` does not skip `Left(NamedError)` steps after an earlier failure, and `NamedError.name` is evaluated outside `ErrorHandler.name`
- **Location:** `core/shared/src/main/scala/teststate/run/Runner.scala:655-661, 748-749` and `core/shared/src/main/scala/teststate/run/History.scala:127-128`
- **Current Code:**
```scala
// Runner.scala:748-749
            case Left(NamedError(n, e)) =>
              EM.pure(p :+ History.Step(n, Fail(e)))

// History.scala:127-128
    def addNE(ne: NamedError[FE]): Unit =
      this += Step(ne.name, Fail(ne.error))
```
- **Issue:**
  1. When `p.failed` is already `true`, line 748 still records `Fail(e)` instead of `Skip` for a `Left(NamedError(n, e))` step (inconsistent with `Action.Outer` line 659 and `CoProduct` line 106).
  2. `NamedError.name` can be a lazy `Name` (e.g., from `n(None)` in `ActionOps.pmapR`/`pmapO`, `CheckOps.pmapO`, `Dsl.chooseAttempt`). Neither `Runner.scala:749` nor `History.Builder.addNE` evaluates `n` through `attempt.name(...)`, so a throwing lazy `Name` escapes `Runner` and crashes during `ReportFormat.format`.
- **Proposed Change:** In `Runner.scala:748-749`:
```scala
            case Left(NamedError(n, e)) =>
              val name = attempt.name(NameFn.const(n), None)
              EM.pure(p :+ History.Step(name, if (p.failed) Skip else Fail(e)))
```
  And evaluate `ne.name` safely via `attempt.name(NameFn.const(ne.name), None)` in `History.Builder.addNE` (keeping a compatibility overload if needed).

---

### 30. `ReportFormat.Default.format` throws `NullPointerException` when `DisplayError.display` returns `null`, and hardcodes a 6-space indent for multiline step names
- **Location:** `core/shared/src/main/scala/teststate/run/ReportFormat.scala:69-75`
- **Current Code:**
```scala
        val stepDesc1 = step.name.value
        val stepDesc2 = stepDesc1.replace("\n", "\n      ")
        val multilineStepDesc = stepDesc2.length != stepDesc1.length
        sb append stepDesc2
        for (failure <- optionFailure) {
          val errorMsg = de.display(failure.failure)
          if (errorMsg.nonEmpty) {
```
- **Issue:**
  1. Unlike `Report.scala:18` (`Option(displayError display err).filter(_.nonEmpty)`), line 75 calls `errorMsg.nonEmpty` directly. When `ErrorHandler[String](_.getMessage)` catches an exception with `getMessage == null` (e.g., `new NullPointerException()`), formatting throws `NullPointerException`.
  2. Line 70 hardcodes 6 spaces (`"\n      "`), which only aligns at `indent == 2` with `s.indent == "  "` and a 1-char flag (`2*2 + 2 = 6`). At other depths (root, Groups, SubTests) or with custom `s.indent`, continuation lines are misaligned, and `String.replace` is called on every single-line step.
- **Proposed Change:** Guard null with `if ((errorMsg ne null) && errorMsg.nonEmpty)` and compute the continuation indent dynamically:
```scala
        val stepDesc1 = step.name.value
        val multilineStepDesc = stepDesc1.indexOf('\n') >= 0
        if (multilineStepDesc)
          sb append stepDesc1.replace("\n", "\n" + (s.indent * indent) + "  ")
        else
          sb append stepDesc1
```

---

### 31. `History.resultStep` uses reference equality (`eq`), breaking `rootFailurePath` and `Report.failureReason` for structurally equal `Fail` instances
- **Location:** `core/shared/src/main/scala/teststate/run/History.scala:37-38`
- **Current Code:**
```scala
  def resultStep: Option[Step[E]] =
    steps.find(_.result eq result)
```
- **Issue:** `Result.Fail` is a `final case class`, not a singleton. If a `History` is constructed with a structurally equal but distinct `Fail` instance (`History(Vector(Step(n, Fail(e))), Fail(e))`), `_.result eq result` is `false`, causing `resultStep` to return `None`, `rootFailurePath` to return `Vector.empty`, and `Report.failureReason` to drop the failing step's name.
- **Proposed Change:**
```scala
  def resultStep: Option[Step[E]] =
    steps.find(s => (s.result eq result) || (s.result == result))
```

---

### 32. `History.Builder.++=` double-counts `stats.checks` and silently drops `h.result` when `h.steps` is empty
- **Location:** `core/shared/src/main/scala/teststate/run/History.scala:111-120`
- **Current Code:**
```scala
    def +=(s: Step[FE]): Unit = {
      b += s
      r += s.result
      if (s.result != Skip)
        stats.checks += 1
    }

    def ++=(h: History[FE]): Unit =
      h.steps foreach (this += _)
```
- **Issue:** `History.Builder` is public (`History.newBuilder`). Appending an already-built `History` via `b ++= h` increments `stats.checks` for every top-level step in `h.steps` (double-counting checks already recorded, or counting parent group steps as checks) and drops `h.result` when `h.steps` is empty (e.g., `History(Vector.empty, Fail(e))`).
- **Proposed Change:**
```scala
    def ++=(h: History[FE]): Unit = {
      b ++= h.steps
      r += h.result
    }
```

---

### 33. `Dsl.chooseAttempt` (and `dsl.fail`) passes `name(None)` instead of contextualizing `name` with `Some(a)`
- **Location:** `core/shared/src/main/scala/teststate/dsl/Dsl.scala:117-118, 148-149`
- **Current Code:**
```scala
  private def chooseAttempt[A, B](name: NameFn[A], f: A => E Or SackE[A, B, E]): SackE[A, B, E] =
    Sack.CoProduct(name, f(_).recover(e => sackE(NamedError(name(None), Failure NoCause e))))
...
  def fail(n: ActionName)(err: => E): Actions =
    chooseActionAttempt(n)(_ => Left(err))
```
- **Issue:** Unlike `Runner.scala:57, 112, 117` (which contextualize `CoProduct` names with `Some(i)` / `ros.some`), `chooseAttempt` ignores `a` and passes `name(None)`. Whenever `chooseActionAttempt`, `chooseInvariantAttempt`, `choosePointAttempt`, `chooseAroundAttempt`, or `dsl.fail` returns `Left(e)`, contextual `NameFn`s always display their fallback `None` name (e.g. `Fail <?>` instead of `Fail obs=42 state=99`).
- **Proposed Change:**
```scala
  private def chooseAttempt[A, B](name: NameFn[A], f: A => E Or SackE[A, B, E]): SackE[A, B, E] =
    Sack.CoProduct(name, a => f(a).recover(e => sackE(NamedError(ErrorHandler.byToString.name(name, Some(a)), Failure NoCause e))))
```

---

### 34. `OptionAssertions.Contains.Present[A]` extends `Failure[Nothing]` instead of `Failure[A]`
- **Location:** `core/shared/src/main/scala/teststate/dsl/OptionAssertions.scala:43-53`
- **Current Code:**
```scala
    sealed trait Failure[+A] extends HasErrorString with Product with Serializable
    final case class Missing[A](source: Option[A], query: A)(implicit d: Display[A]) extends Failure[A] {
      ...
    }
    final case class Present[A](query: A)(implicit d: Display[A]) extends Failure[Nothing] {
      override def errorString = s"Shouldn't contain ${d(query)}."
    }
```
- **Issue:** Pattern matching on `f: OptionAssertions.Contains.Failure[Int]` fails to constrain `A` in the `Present(q)` branch, widening `q` to `Any` (copy-pasted from `CollectionAssertions.Contains.Present`, which is a `case object`).
- **Proposed Change:** Change `extends Failure[Nothing]` to `extends Failure[A]` (and optionally make both `Missing[+A]` and `Present[+A]` covariant, matching `Forall.Contained[+A]`).

---

### 35. `Display.byToString` and `Display.Instances.testStateDisplayString` throw `NullPointerException` on `null` (and `testStateDisplayString` boxes every `Char`)
- **Location:** `core/shared/src/main/scala/teststate/typeclass/Display.scala:40-41, 92-102`
- **Current Code:**
```scala
  private val anyToStringFn: Any => String =
    _.toString
...
    implicit val testStateDisplayString: Display[String] =
      build { (sb, s) =>
        if (s.contains('\n')) {
          sb.append(s)
        } else {
          sb append '"'
          s.foreach(escapeChar(sb, '"'))
          sb append '"'
        }
        ()
      }
```
- **Issue:**
  1. **Null crashes:** When an assertion fails on a `null` value (common in Selenium/Java/JS interop), `Equal[String].equal("foo", null)` returns `false`, then `Display[String]` or `Display.byToString` crashes with `NullPointerException` instead of formatting `"null"`.
  2. **Boxing & copies:** `testStateDisplayString` copies multi-line strings through a `StringBuilder` just to return an identical string, and on single-line strings allocates a closure and boxes/unboxes every `Char` via `s.foreach(escapeChar(sb, '"'))` into a default 16-char `StringBuilder`.
- **Proposed Change:**
```scala
  private val anyToStringFn: Any => String =
    String.valueOf(_)
...
    implicit val testStateDisplayString: Display[String] =
      Display { s =>
        if (s eq null)
          "null"
        else if (s.indexOf('\n') >= 0)
          s
        else {
          val len = s.length
          val sb = new StringBuilder(len + 2)
          sb append '"'
          var i = 0
          while (i < len) {
            escapeChar(sb, '"')(s.charAt(i))
            i += 1
          }
          sb append '"'
          sb.result()
        }
      }
```

---

### 36. `ErrorHandler.toStringWithStackTrace` trims indentation only from the first stack frame and leaves trailing `\r` on CRLF platforms
- **Location:** `core/shared/src/main/scala/teststate/typeclass/ErrorHandler.scala:47-62`
- **Current Code:**
```scala
      val lines = if (traceOnly.isEmpty) Nil else traceOnly.split('\n').toList
      val st = stackTraceMod(lines).mkString("\n").trim
      if (st.isEmpty)
        errStr
      else
        s"$errStr\n$st"
```
- **Issue:**
  1. Calling `.trim` on the joined `mkString("\n")` strips the leading `\t` from line 1 only while leaving `\t` on lines 2..N.
  2. `traceOnly.split('\n')` leaves trailing `\r` on every line on Windows (`\r\n`), breaking `$`-anchored `Pattern` matchers and embedding `\r` in the result.
- **Proposed Change:**
```scala
      val lines = if (traceOnly.isEmpty) Nil else traceOnly.linesIterator.toList
      val modLines = stackTraceMod(lines)
      if (modLines.isEmpty || modLines.forall(_.trim.isEmpty))
        errStr
      else
        s"$errStr\n${modLines.mkString("\n")}"
```

---

### 37. Scala.js `Platform.threadSleep` uses `System.err.print` without a newline, silently buffering/dropping the warning
- **Location:** `core/js/src/main/scala/teststate/typeclass/Platform.scala:7-9`
- **Current Code:**
```scala
  @nowarn("cat=unused")
  def threadSleep(timeMs: Long): Unit =
    System.err.print("Thread.sleep() unavailable on JavaScript.")
```
- **Issue:** Scala.js's `JSConsoleBasedPrintStream` (`System.err`) buffers characters until a `'\n'` is written or `flush()` is called before invoking `console.error(...)`. Without a newline, the warning is silently swallowed unless something else writes a newline to `System.err`, and repeated calls concatenate onto one line.
- **Proposed Change:** Use `System.err.println("Thread.sleep() unavailable on JavaScript.")`.

---

### 38. `DisplayFailure.expectNotEqual` delegates to `expectedToChange`, producing misleading failure messages on `not.equal`, `not.changeTo`, `not.increaseBy`, and `not.decreaseBy`
- **Location:** `core/shared/src/main/scala/teststate/dsl/DisplayFailure.scala:5-8, 22-26, 50-51` and `core/shared/src/main/scala/teststate/dsl/Dsl.scala:279-281`
- **Current Code:**
```scala
  final def expectNotEqual[A <: AA](unexpected: A, actual: A)(implicit s: Display[A], e: Equal[A]): Option[E] =
    if (e.equal(unexpected, actual))
      Some(expectedToChange(actual))
    else
      None
...
    def expectedToChange[A](a: A)(implicit s: Display[A]) =
      s"Expected ${s(a)} to change, but it didn't."
```
- **Issue:** Static point assertions like `focus.assert.not.equal(5)` report `"Expected 5 to change, but it didn't."` when no action or change occurred, and `focus.assert.not.increaseBy(2)` when `7 -> 9` reports `"Expected 9 to change, but it didn't."` even though the value *did* change.
- **Proposed Change:** Add a default method `def expectedNotEqual[A <: AA](unexpected: A, actual: A)(implicit s: Display[A]): E = expectedToChange(actual)` on `DisplayFailure`, override it in `DisplayFailure.ToString` (e.g., `s"Got ${s(actual)}, which wasn't expected."`), call `expectedNotEqual` in `expectNotEqual`, keep `FocusValue.AssertOps.change` explicitly using `expectedToChange` when `positive == true`, and update `DslTest.scala:279`.

---

### 39. `SeleniumExt` `WebElementExt.classes()` (and `DomZipperSeleniumF.classes`) splits only on ASCII space (`" +"`), breaking multiline/tab-separated `class` attributes
- **Location:** `util-selenium/src/main/scala/teststate/selenium/util/SeleniumExt.scala:74-80` (delegated to by `dom-zipper-selenium/src/main/scala/teststate/domzipper/selenium/DomZipperSeleniumF.scala:138-139`)
- **Current Code:**
```scala
    def classes(): Set[String] = {
      val clsStr = Option(self.getAttribute("class")).fold("")(_.trim)
      if (clsStr.isEmpty)
        Set.empty
      else
        clsStr.split(" +").toSet
    }
```
- **Issue:** HTML `class` attributes are separated by any ASCII whitespace (` `, `\t`, `\n`, `\r`, `\f`). `<div class="foo\n  bar">` returns `Set("foo\n", "bar")` in Selenium (diverging from `DomZipperJs` and `DomZipperJsoup`, which return `Set("foo", "bar")`). `String.split(" +")` also recompiles the regex on every call.
- **Proposed Change:** Precompile `private val whitespaceRegex = java.util.regex.Pattern.compile("\\s+")` in `Internals` and use `whitespaceRegex.split(clsStr).toSet`.

---

### 40. `JsoupElement.parent` returns `Document` (`#root`) for `<html>`, desyncing `FastDomZipperSelenium.html(driver).parent` from `DomZipperSelenium`
- **Location:** `dom-zipper-jsoup/src/main/scala/teststate/domzipper/jsoup/JsoupElement.scala:21-22`
- **Current Code:**
```scala
  def parent: Option[JsoupElement] =
    Option(underlying.parent).map(JsoupElement.apply)
```
- **Issue:** In DOM standards, `Document` is not an `Element`, so both `DomZipperJs.root.parent` and `DomZipperSelenium.html(driver).parent` fail cleanly. Because Jsoup's `Document extends Element` (`#root`), `<html>.parent()` returns `Document`. Consequently, `FastDomZipperSelenium.failToOption.html(driver).parent` eagerly succeeds on `fast` and returns `Some(...)` (disagreeing with `DomZipperSelenium.failToOption.html(driver).parent == None`), then fails later when `.dom()` is called.
- **Proposed Change:** Filter out `org.jsoup.nodes.Document`:
```scala
  def parent: Option[JsoupElement] =
    Option(underlying.parent).filterNot(_.isInstanceOf[org.jsoup.nodes.Document]).map(JsoupElement.apply)
```

---

### 41. `DomZipperJsF.matches` and `DomZipperJsoupF.matches` bypass `ErrorHandler[F]` on invalid CSS selectors
- **Location:** `dom-zipper/js/src/main/scala/teststate/domzipper/DomZipperJsF.scala:111-112` and `dom-zipper-jsoup/src/main/scala/teststate/domzipper/jsoup/DomZipperJsoupF.scala:93-94`
- **Current Code:**
```scala
// DomZipperJsF.scala:111-112
  override def matches(css: String): F[Boolean] =
    F pass dom.matches(css)

// DomZipperJsoupF.scala:93-94
  override def matches(sel: String): F[Boolean] =
    F pass dom.matches(sel)
```
- **Issue:** Unlike `DomZipperSeleniumF.matches` (which wraps execution in `F.attempt(...)`), both `DomZipperJsF.matches` and `DomZipperJsoupF.matches` use `F pass`, throwing `SyntaxError` / `SelectorParseException` directly and bypassing `failToOption`/`failToEither`. (Note also that under `dom-zipper-sizzle`, `DomZipperJsF.matches` uses native `dom.matches` rather than `Sizzle.matchesSelector`, so Sizzle-only selectors like `:contains('foo')` work in queries but fail in `.matches`.)
- **Proposed Change:** Wrap both in `F.attempt(...)` (`F.attempt(dom.matches(css))` and `F.attempt(dom.matches(sel))`), which is zero-overhead and behavior-preserving for `ErrorHandler.Throw` while properly handling errors for `ReturnOption`/`ReturnEither`.

---

### 42. `DomZipperJsoupF.Constructors.parseBody` drops leading `<style>`/`<script>`/`<meta>`/`<link>` tags when passed body inner HTML
- **Location:** `dom-zipper-jsoup/src/main/scala/teststate/domzipper/jsoup/DomZipperJsoupF.scala:41-45`
- **Current Code:**
```scala
    def parseBody(bodyHtml: String)(implicit scrub: HtmlScrub): DomZipperJsoupF[F, Dom] = {
      // Jsoup is weird
      val j = Jsoup.parse(s"<html>$bodyHtml</html>").selectFirst("body")
      apply("body", j)
    }
```
- **Issue:** When `bodyHtml` does not begin with `<body...>`, HTML5's `before head` insertion mode moves leading `<style>`, `<script>`, `<meta>`, `<link>`, `<title>`, and `<noscript>` elements into `<head>`, so `.selectFirst("body")` silently drops them.
- **Proposed Change:** Add a precompiled regex `private val startsWithBodyTag = "(?is)^\\s*<body(?:\\s|>)".r` on `object DomZipperJsoupF` and wrap accordingly:
```scala
    def parseBody(bodyHtml: String)(implicit scrub: HtmlScrub): DomZipperJsoupF[F, Dom] = {
      // Jsoup is weird
      val wrapped =
        if (startsWithBodyTag.findFirstIn(bodyHtml).isDefined)
          s"<html>$bodyHtml</html>"
        else
          s"<html><body>$bodyHtml</body></html>"
      val j = Jsoup.parse(wrapped).selectFirst("body")
      apply("body", j)
    }
```

---

### 43. `ExtCats.catsMonoidMonoComposableEmpty` is ambiguous for `Monoid[Points[O, S, E]]`
- **Location:** `ext-cats/shared/src/main/scala/teststate/ExtCats.scala:10-14`
- **Current Code:**
```scala
  implicit def catsMonoidMonoComposableEmpty[Op, A](implicit e: Empty[A], c: T.PolyComposable.Mono[Op, A]): Monoid[A] =
    new Monoid[A] {
      override def empty               = e.instance
      override def combine(x: A, y: A) = c.compose(x, y)
    }
```
- **Issue:** Because `Op` is unconstrained and `Points[O, S, E]` has two `PolyComposable.Mono` instances (`CoreComposition.Implicits.checksMonoComposable` for `AndOp` and `CoreComposition2.Implicits.pointsMonoComposable` for `HPSeqOp`) at equal priority, resolving `Monoid[Points[O, S, E]]` (e.g., `List[dsl.Points].combineAll`) fails to compile with an ambiguous implicit error on both Scala 2.13 and Scala 3.3.
- **Proposed Change:** Split into prioritized `AndOp` and `SeqOp` implicits (matching `PolyComposable.ToOps`):
```scala
trait ExtCatsLowPri extends T.Equal.ImplicitsLowPri {
  implicit def catsMonoidMonoComposableSeq[A](implicit e: Empty[A], c: T.PolyComposable.Mono[T.PolyComposable.SeqOp, A]): Monoid[A] =
    new Monoid[A] {
      override def empty               = e.instance
      override def combine(x: A, y: A) = c.compose(x, y)
    }
}

trait ExtCats extends ExtCatsLowPri {
  implicit def catsMonoidMonoComposableAnd[A](implicit e: Empty[A], c: T.PolyComposable.Mono[T.PolyComposable.AndOp, A]): Monoid[A] =
    new Monoid[A] {
      override def empty               = e.instance
      override def combine(x: A, y: A) = c.compose(x, y)
    }
  ...
}
```

---

### 44. Build configuration defects (`sourceMapsToGithub`, `Test / scalacOptions`, `scalafix.sbt`, unused `extCats` dependency, `CI` env var forwarding)
- **Locations:**
  1. `project/Lib.scala:67`: `val a = p.base.toURI.toString.replaceFirst("[^/]+/?$", "")` — For all 5 `crossProject` JS modules (`coreJS`, `domZipperJS`, `extCatsJS`, `extNyayaJS`, `utilJS`), `p.base` is `<repo>/<module>/js` (two levels deep). Stripping only one segment produces 404 GitHub source-map URLs missing `<module>/`.
     - **Fix:** `val a = (LocalRootProject / baseDirectory).value.toURI.toString`.
  2. `project/Build.scala:34, 54`: `Test / scalacOptions --= Seq("-Wvalue-discard", "-Ywarn-dead-code")` — Scala 2 adds `"-Ywarn-value-discard"` (line 34), not `"-Wvalue-discard"`, so value-discard warnings remain enabled in `Test` on Scala 2 while disabled on Scala 3.
     - **Fix:** Include `"-Ywarn-value-discard"` in the `--=` list (or use `"-Wvalue-discard"` in `scalac2Flags`).
  3. `scalafix.sbt:1-8`: Manually adds `"-Yrangepos"` via `ThisBuild / scalacOptions` even though `semanticdbEnabled := true` already adds it on Scala 2 (duplicating `-Yrangepos`), and because `ThisBuild / scalaVersion` stays on Scala 2 unless switched globally, per-project Scala 3 switches inherit unknown flag `-Yrangepos`.
     - **Fix:** Remove lines 1–6, keeping only `ThisBuild / semanticdbEnabled := true`.
  4. `project/Build.scala:198`: `extNyaya` declares `.dependsOn(core, extCats)` even though `ext-nyaya` never references `ExtCats`, publishing a spurious transitive Compile dependency on `ext-cats`.
     - **Fix:** Change to `.dependsOn(core)`.
  5. `project/Build.scala:83`: `Test / javaOptions += ("-DCI=" + System.getProperty("CI", ""))` — `Lib.inCI` reads both `System.getProperty("CI")` and `System.getenv("CI")`, but `testSettingsCI` only forwards the system property. Running `CI=1 sbt test` leaves `TestUtil.CI` as `false` in forked test JVMs.
     - **Fix:** `Test / javaOptions += ("-DCI=" + (if (inCI) "1" else ""))`.

---

### 45. Resource leaks in `example-selenium` (`WebDriver`, `MultiBrowser`, and `ExecutorService`)
- **Locations:**
  - `example-selenium/src/test/scala/teststate/example/selenium/SeleniumExample.scala:12-16, 37-48`
  - `example-selenium/src/test/scala/teststate/example/selenium/SeleniumExample2.scala:73-84`
- **Issue:**
  - `SeleniumExample`: `driver.quit()` is not in a `finally` block (and `openBrowser()` leaks `driver` if `driver.get(...)` throws), leaking browser processes on failure.
  - `SeleniumExample2`: `ec` (`Executors.newFixedThreadPool(4)`) is never shut down (leaking 4 non-daemon threads), and `mb.close()` is not in a `finally` block (leaking browsers if `Await.result` throws/times out).
- **Proposed Change:** Wrap `driver` in `try ... finally driver.quit()` in `SeleniumExample`, and wrap `ec` and `mb` in `try ... finally` blocks calling `mb.close()` and `ec.shutdown()` in `SeleniumExample2`.

---

### 46. Broken shell scripts in `bin/`
- **Locations:**
  - `bin/todo:2`, `bin/todo-count:2, 6`, `bin/todo-list:2, 6-11`
  - `bin/latest-version-chromedriver:18-24`, `bin/latest-version-geckodriver:1-4`
- **Issue:**
  1. `bin/todo*`: `readlink -e` is GNU-only (fails on macOS so `cd "$(dirname "")"/..` leaves the repo into its parent directory); `bin/todo-list` uses gawk-only 3-arg `match(..., a)` (syntax error on BSD `awk`/`mawk`), captures `"shared"`/`"jvm"`/`"js"` instead of the module name for cross-projects, uses deprecated `egrep`/`fgrep`, scans `target`/`.bloop`, omits `-H` on `grep`, and leaves `$colour` unquoted. `bin/todo-count` prints a blank line on 0 matches.
  2. `bin/latest-version-chromedriver`: `chromedriver.storage.googleapis.com` stopped publishing after Chrome 114 (Chrome 115+ uses Chrome for Testing); uses lexicographic `sort` instead of `sort -V`, GNU-only `\n` in `sed` replacement, deprecated `fgrep`, `curl -s` without `-f`, and `exec` on a pipeline stage.
  3. `bin/latest-version-geckodriver`: Lacks `set -euo pipefail`, scrapes HTML instead of the `Location` redirect header (`curl -fsSI`), uses GNU-only `\n` in `sed` replacement, and uses `exec` before a pipeline.
- **Proposed Change:**
  - In `bin/todo*`: resolve script directory portably with `script_dir="$(cd "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)"`, prune `target`/`.bloop`/`./project` in `find`, use `grep -F -H --color="$colour" -n TODO`, group by `split($1, a, "/")` -> `a[1]` in POSIX `awk`, and guard `END{if (t != "") print t}` in `todo-count`.
  - In `bin/latest-version-chromedriver`: query `https://googlechromelabs.github.io/chrome-for-testing/LATEST_RELEASE_${major_ver}` with `curl -fsS`.
  - In `bin/latest-version-geckodriver`: add `set -euo pipefail` and extract the tag from `curl -fsSI https://github.com/mozilla/geckodriver/releases/latest | tr -d '\r' | sed -n 's|^[Ll]ocation: .*/releases/tag/v||p'`.

---

### 47. Dead diagram/CI URLs, broken anchor link, and non-compiling / stale API snippets in docs
- **Locations:**
  1. **Dead links & badges:**
     - `README.md:5`: defunct `travis-ci.org` badge (CI is GitHub Actions on `main`).
     - `README.md:19`: broken anchor `#supportexamples` (heading is `# Support` -> `#support`).
     - `README.md:86`, `doc/COMPOSE.md:79`, `doc/DSL.md:25, 42`, `doc/TYPES.md:46`, `doc/changelog/2.2.0.md:27`: diagrams point to dead `https://rawgit.com/japgolly/test-state/master/doc/*.gv.svg` (use relative paths like `doc/retries.gv.svg` / `runner.gv.svg`).
  2. **Incorrect / non-compiling code snippets:**
     - `doc/USAGE.md:13, 51-59, 79`: stale `TestStateVer = "2.4.1"`; falsely claims `domzipper.{jsoup,selenium,sizzle}.Exports` already extend Core (`teststate.Exports`); omits `teststate.selenium.Exports`; shows Scalaz `.unsafePerformIO` on `cats.effect.IO` instead of `.unsafeRunSync()`.
     - `doc/COMPOSE.md:65`: `Plan.actions` does not exist (it is `Plan.action`, singular).
     - `doc/SELENIUM.md:25, 73`: `Dsl.action(...)` does not compile (`object Dsl` has no `.action`; must be called on a `dsl` instance); stray `_` in `webDriver => ..._`.
     - `doc/TYPES.md:61, 72-73` and `doc/runner.gv:15`: references removed `Attempt[+E]` (now `ErrorHandler[+E]`), removed `cats.data.Xor`, and deprecated `.run(new Ref)` instead of `.withRef(new Ref).run()`.
     - `example-react/README.md:51, 77, 112, 132`: references removed `HtmlDomZipper` instead of `DomZipperJs`.
     - `doc/changelog/3.2.0.md:11`: unbalanced parentheses `.test((???)`.

---

## Performance & Allocation Optimisations

### 48. `DomZippersFastAndSlow.slowOnly` executes every navigation/collection query twice (2× WebDriver round-trips)
- **Location:** `dom-zipper/shared/src/main/scala/teststate/domzipper/DomZippersFastAndSlow.scala:71-73, 199-201, 254-255`
- **Current Code:**
```scala
  def slowOnly(): F[DomZippersFastAndSlow[F, Dom, Dom]] =
    pos.slowOnly().map(_.toDomZipperRoot)
...
  def slowOnly[F[_], Z[f[_], a] <: DomZipper[f, D, a, Z], D, A](slow: Z[F, A])(implicit F: ErrorHandler[F]): AtHome[F, A] =
    apply[F, Z, D, A, Z, D, A](slow, slow)
...
    def slowOnly(): F[FastAndSlow[F, SlowF, SX, SD, SlowF, SX, SD]] =
      slow().map(s => FastAndSlow(s, () => F.pass(s), s.isCapable))
```
- **Issue:** Putting the same slow zipper in both the `fast` and `slow` slots runs every `apply`, `child`, `parent`, `collect*`, and `children*` query eagerly on `fast` *and* queues an identical query on `slow`, doubling WebDriver round-trips (`2k` instead of `k`) and risking desync if the DOM changes between navigation and `.dom()`.
- **Proposed Change:** Since `DomZippersFastAndSlow` is `sealed`, add a private `SlowOnly` subclass storing only a single underlying zipper `Z[F, SD]` and `peek`, delegating directly to it with zero duplicate queries (keeping `FastAndSlow#slowOnly()` intact for binary compatibility).

---

### 49. `DomZipper.exists(sel, suchThat)` evaluates `suchThat` on all matched elements instead of short-circuiting
- **Location:** `dom-zipper/shared/src/main/scala/teststate/domzipper/DomZipper.scala:179-180` and `dom-zipper/shared/src/main/scala/teststate/domzipper/DomZipperBase.scala:109-113`
- **Current Code:**
```scala
  def exists(sel: String, suchThat: Self[F, A] => Boolean): Boolean =
    collect0n(sel).filter(suchThat).nonEmpty
```
- **Issue:** `collect0n(sel).filter(suchThat).nonEmpty` evaluates `rawResults.filter(suchThat)`, invoking `suchThat` on every matched element and allocating a filtered `Vector` just to check emptiness. In Selenium, this performs `N` WebDriver round-trips instead of stopping at the first match.
- **Proposed Change:** Change `DomZipper.exists(sel, suchThat)` to `collect0n(sel).rawResults.exists(suchThat)`, and override it in `DomZipperBase` to `runCssQuery(sel).exists(dom => suchThat(addLayer(Layer("collect", sel, dom))))` to also avoid wrapping unmatched elements.

---

### 50. `Runner.Progress.prepareNext` causes O(N²) tail copying on `CoProduct`s yielding multi-element `Product`s and allocates per step
- **Location:** `core/shared/src/main/scala/teststate/run/Runner.scala:67-68, 96-102`
- **Current Code:**
```scala
          case Sack.Product(as) =>
            as.length match {
              case 0 if tail.isEmpty => None
              case 0                 => queue(tail, Sack.empty)
              case 1                 => queue(as.head, tail)
              case _                 => queue(as.head, Sack.append(Sack.Product(as.tail), tail))
            }
```
- **Issue:** When `N` `CoProduct`s each expand to multi-element `Product`s ahead of a long `tail`, `Sack.append(Sack.Product(as.tail), tail)` copies all remaining `N - i` elements on each step (O(N²)). Even for flat `Product`s (e.g., 100,000 actions), `as.tail` and `Sack.Product(...)` allocate on every step.
- **Proposed Change:** Replace `ActionQueue.tail: Actions` with a lightweight private cursor stack (`End` / `Slice(as: Vector[Actions], idx: Int, next: ActionStack)` / `Push(a: Actions, next: ActionStack)`), giving O(1) pushes and zero `Vector.tail` / `Sack.Product` allocations.

---

### 51. `Runner.subtest` recomputes `nonInitialInvariants & test.invariants`, reallocates `reObserve`, and re-unpacks static invariants on every action
- **Location:** `core/shared/src/main/scala/teststate/run/Runner.scala:390, 665-671`
- **Current Code:**
```scala
// inside EM.tailrecA loop (per action):
                val reObserve: () => F[FE Or (R, O)] =
                  () => EM.point {
                    val ref = refFn()
                    observeNoRetry(test, ref).map((ref, _))
                  }

                val invariants = nonInitialInvariants & test.invariants
```
- **Issue:** Neither `reObserve` nor `invariants` depends on the current step `p`, yet both are recreated on every action (allocating and concatenating `Vector`s inside subtests). Furthermore, `UnpackChecks.invariants(invariants, p.ros)` traverses the entire `invariants` `Sack` and constructs 3 `UniqueListBuilder`s on every action even when `!coproductFound` (completely static invariants).
- **Proposed Change:** Hoist `invariants` and `reObserve` out of `go` to `subtest` scope, and lazily cache the unpacked `UnpackChecks.invariants` result when `!coproductFound` so static invariants are unpacked once per `subtest`.

---

### 52. `Dsl.ActionB.apply` and `update` perform two nested `EM.map` calls per action execution
- **Location:** `core/shared/src/main/scala/teststate/dsl/Dsl.scala:126-139`
- **Current Code:**
```scala
    def apply[U](f: ROS => F[U]): Actions =
      attempt(f.andThen(EM.map(_)(_ => None)))
...
    def update(f: ROS => F[S]): Actions =
      updateBy(i => EM.map(f(i))(Function.const))
```
- **Issue:** Both `apply` (the most common action builder) and `update` run two consecutive `EM.map` calls (allocating an extra `Future` and scheduling an extra `ExecutionContext` hop on every action for async `ExecutionModel`s).
- **Proposed Change:** Implement `apply` and `update` directly via `full` with a single `EM.map` (capturing only `i.state`, not `i: ROS`):
```scala
    def apply[U](f: ROS => F[U]): Actions =
      full { i =>
        val nextS: E Or S = Right(i.state)
        val next: E Or (O => E Or S) = Right(_ => nextS)
        EM.map(f(i))(_ => next)
      }

    def update(f: ROS => F[S]): Actions =
      full(i => EM.map(f(i)) { s =>
        val nextS: E Or S = Right(s)
        Right(_ => nextS)
      })
```

---

### 53. `CollectionAssertions` and `FocusColl.size` unnecessary allocations & traversals
- **Locations:**
  1. `core/shared/src/main/scala/teststate/dsl/CollectionAssertions.scala:411-420`: `EqualIncludingOrder.Pos` copies both `source` and `expect` into fresh `Vector`s via `.iterator.toVector` even when they pass and even when already `Vector`s or reusable `Iterable`s.
     - **Fix:** For reusable `scala.collection.Iterable[_]` inputs, check `knownSize` and `source.iterator.corresponds(expect.iterator)(eq.equal)` first, only converting to `Vector` (reusing existing `Vector`s directly) on mismatch.
  2. `core/shared/src/main/scala/teststate/dsl/CollectionAssertions.scala:154-157, 214-235`: `ContainsAll.missing`, `ContainsSome.apply`, and `ContainsNone.apply` iterate all of `source` (and `ContainsAll.missing` copies `source` into a `Set`) even when `query`/`blacklist` is empty.
     - **Fix:** Short-circuit when `query.isEmpty` / `blacklist.isEmpty`.
  3. `core/shared/src/main/scala/teststate/dsl/Dsl.scala:425`: `FocusColl.size` uses `_.iterator.size` (always O(n)) instead of checking `c.knownSize` first (`if (ks >= 0) ks else c.iterator.size`).

---

### 54. `Retry.Policy.retryFnI` evaluates `failed(initialA)` twice, takes an extra `tailrec` step on success, and `Policy.never` allocates & calls `EM.now` per failure
- **Location:** `core/shared/src/main/scala/teststate/run/Retry.scala:34-65`
- **Issue:**
  1. `failed(initialA)` is evaluated on line 36 and immediately again on line 41.
  2. When a retry succeeds (`!failed(a2)`), line 47 still wraps `Left((a2, Some(retryCtx2)))` and performs an extra `EM.tailrec` iteration just to check `failed(a2)` and return `EM.pure(Right(a2))`.
  3. `def never: Policy` allocates a new closure on every `Plan.test` / `SubTest`, and even with `Policy.never` every failing check enters `EM.tailrec`, calls `EM.now` (`Instant.now()`), and allocates `Retry.Ctx`.
- **Proposed Change:** Make `val never: Policy = apply((_, _) => None)`, add `def isNever: Boolean = nextTry eq Policy.never.nextTry`, fast-path `if (isNever || !failed(initialA)) EM.pure(initialA)`, and check `failed(a2)` directly inside `EM.map(retryF(a))(a2 => if (failed(a2)) Left((a2, Some(retryCtx2))): Out else Right(a2))`.

---

### 55. `HtmlScrub.joinLines` regex has quadratic backtracking on multi-line whitespace after `>` and `removeComments` misses `\u0000`
- **Location:** `dom-zipper/shared/src/main/scala/teststate/domzipper/HtmlScrub.scala:26-32`
- **Current Code:**
```scala
  val removeComments: HtmlScrub =
    replaceAll("<!--[^\u0000]*?-->", "")

  val joinLines: HtmlScrub =
    replaceAll(">[\n\r\t ]*\n[\n\r\t ]*<", "><") >> replaceAll("[\n\r\t ]*\n[\n\r\t ]*", " ")
```
- **Issue:** Allowing `\n` in both `[\n\r\t ]*` groups causes O(k × N) / O(N²) backtracking whenever `>` is followed by multiple blank/indented lines and non-`<` text. Also, `[^\u0000]*?` fails to strip comments containing a NUL char, whereas `[\s\S]*?` matches all characters on both JVM and JS.
- **Proposed Change:**
```scala
  val removeComments: HtmlScrub =
    replaceAll("<!--[\\s\\S]*?-->", "")

  val joinLines: HtmlScrub =
    replaceAll(">[\r\t ]*\n[\n\r\t ]*<", "><") >> replaceAll("[\r\t ]*\n[\n\r\t ]*", " ")
```

---

### 56. Minor per-call allocation optimisations across `dom-zipper`, `ext-selenium`, `util`, and `util-selenium`
- **Locations:**
  1. `dom-zipper/shared/src/main/scala/teststate/domzipper/DomZippersFastAndSlow.scala:225-226`: `FastAndSlow.rootRomFn` is an instance `val`, allocating a new closure on every navigation step despite not capturing `this`. Share a single private companion `val` (keeping `def rootRomFn` for compatibility).
  2. `ext-selenium/src/main/scala/teststate/selenium/Internal.scala:11-25`: `Fn0UnitExt.>>` and `AnyToUnitExt.>>` always wrap even when `self eq doNothing0` / `self eq doNothing1` (or `next eq doNothing1`). Short-circuiting avoids extra closures on every `Tab` (`MultiBrowser` always registers `afterClosed` on a `doNothing0` tab).
  3. `ext-selenium/src/main/scala/teststate/selenium/GrowthStrategy.scala:30-31, 42`: Make `singleBrowser` a `val` instead of a `def` allocating per call, and replace `x.zipWithIndex.minBy(_._1)._2` with a zero-allocation `while` loop tracking `(minIdx, minVal)`.
  4. `util/shared/src/main/scala/teststate/util/CssUtil.scala:7-47`: Cache the constant default `(true, true, true)` CSS string (~1,350 chars) and pre-size `new StringBuilder(1400)` for custom combinations.
  5. `util-selenium/src/main/scala/teststate/selenium/util/SeleniumExt.scala:48-58`: Hoist the constant `addStyleTag` JS string (`"""...""".stripMargin.trim`) to a `private val` in `Internals`.
  6. `util/shared/src/main/scala/teststate/util/Distributive.scala:24-46`: Cache singleton instances for `fn1`, `fn2`, and `fn3` (returning via `.asInstanceOf[...]`, matching `Equal.by_==`) instead of allocating per implicit resolution.
  7. `util/shared/src/main/scala/teststate/util/StdlibUtil.scala:99` and `ext-selenium/src/main/scala/teststate/selenium/MultiBrowser.scala:116`: Replace `.indices.contains(i)` (allocates a `Range`) with `i >= 0 && i < length`.

---

## Low-Severity Defects, Cleanup & Test Suite Issues

### 57. Minor correctness & API polish items across `core` and `ext-selenium`
- **Locations:**
  1. `core/shared/src/main/scala/teststate/core/checks.scala:137-142`: `Invariant.invariantInstanceNamedOps` eagerly evaluates `n(oba)` inside `NameFn.const(n(oba))` even when `rename`/`renameContextFree` discards the old name. Change `NameFn.const(n(oba))` to `NameFn(_ => n(oba))`.
  2. `core/shared/src/main/scala/teststate/dsl/Dsl.scala:212-213, 224-228`: `FocusValue.test` and `testAround` evaluate by-name `focusName` eagerly (`desc(focusName)` instead of `Name(desc(focusName))`), and `FocusValue.test` evaluates `focusFn(os)` twice on failure (`error compose focusFn` + `testFn compose focusFn`). Cache `val a = focusFn(os)` (matching `testAround`).
  3. `core/shared/src/main/scala/teststate/data/Sack.scala:26-28`: `Sack.Product.isEmpty` checks `contents.isEmpty`, returning `false` for nested empties like `Sack.Product(Vector(Sack.empty))`. Change to `contents.forall(_.isEmpty)`.
  4. `core/shared/src/main/scala/teststate/run/ReportFormat.scala:184-188`: `StatsFormat._withoutTime` formats 1 retry as `"(with 1 retries)"`. Use `if (s.retries == 1) " retry)" else " retries)"`.
  5. `core/shared/src/main/scala/teststate/run/Report.scala:51-55`: `Report.exception` wraps fatal errors with `new RuntimeException(e.getMessage)`, turning `StackOverflowError` (`getMessage == null`) into `RuntimeException: null` and losing the original exception type. Use `new RuntimeException(e.toString)`.
  6. `core/shared/src/main/scala/teststate/data/ROS.scala:4, 31`: `OS` and `ROS` override `equals`/`hashCode` but not `toString`, producing opaque `teststate.data.OS@<hex>` in `Display.byToString` and `dsl.print(identity)`. Add `toString`.
  7. `core/shared/src/main/scala/teststate/dsl/CollectionAssertions.scala:439-441`: `EqualIncludingOrder.Matched.errorString` returns `"Set members match."` (copy-pasted from `EqualIgnoringOrder.Matched` even though `EqualIncludingOrder` compares ordered sequences; note `CollectionAssertionsTest.scala:187` currently asserts this string).
  8. `ext-selenium/src/main/scala/teststate/selenium/MultiBrowser.scala:102, 172-181`: `removeTab` matches browsers via `instances.indexWhere(_.driver eq driver)`, which breaks when tests use `null: WebDriver` or a shared mock driver across multiple browsers. Match on `browser.mutex eq mutex` instead.
  9. **Unused / redundant type parameters:**
     - `core/shared/src/main/scala/teststate/data/Or.scala:31, 49, 67, 140`: unused `B` on `Or.liftLeft[A, B](o: Option[A])`; redundant `C >: A`/`D >: B` on `map`, `set`, `leftMap` (breaks single-type-arg calls like `or.map[Int](...)`).
     - `core/shared/src/main/scala/teststate/dsl/Dsl.scala:141`: unused `[U]` on `ActionB.full[U]`.
     - `core/shared/src/main/scala/teststate/core/NamedOps.scala:54`: unused `I` on `sackInstanceNamedOpsBA[A, B, I]`.
     - `ext-selenium/src/main/scala/teststate/selenium/Internal.scala:11`: unused `[A]` on `Fn0UnitExt[A]`.
  10. `dom-zipper/js/src/main/scala/teststate/domzipper/DomZipperJsF.scala:134`: ScalaDoc typo (`expected to return \`A\`` should be `` `B` ``).

---

### 58. Dead code, duplicated code, and build cleanup
- **Locations:**
  1. `core/shared/src/main/scala/teststate/run/Runner.scala:37-40`: `Runner.notRightRight` is unused AND broken (`case x: Right[_] => x.isLeft` is always `false`). Remove or fix (`case Right(x) => x.isLeft`) and `@deprecated`.
  2. `core/shared/src/main/scala/teststate/dsl/CollectionAssertions.scala:259-262`: `ContainsOnly.missing` is unreachable dead code on a `sealed` class with a backwards `B <:< A` bound.
  3. `core/shared/src/main/scala/teststate/core/CheckOps.scala:46-49`: `EitherOsExt` is unused (and its `pmapO` is covariant, opposite to every other `pmapO`).
  4. `core/shared/src/main/scala/teststate/run/Runner.scala:73, 77-78, 413-422`: `Progress.failure`, `Progress.++(Steps)`, `Progress.++(History)` (which drops `s.result` on empty steps), and `runHalfChecks`'s `prepend` parameter are unused.
  5. `ext-selenium/src/main/scala/teststate/selenium/TabSupport.scala:70-92`: `TabSupport.Chrome` and `TabSupport.Firefox` duplicate identical `window.open()` / `window.close()` implementations. Extract `trait TypicalJs[D <: WebDriver with JavascriptExecutor] extends Typical[D]` and extend it from both objects.
  6. `dom-zipper/shared/src/main/scala/teststate/domzipper/DomZipper.scala:392, 409-410`: `DomCollection.Container.get` is completely unused, and `Container01.get` ignores `idx`. Deprecate/remove (or validate `idx == 0` in `Container01.get`).
  7. `dom-zipper/shared/src/main/scala/teststate/domzipper/ErrorHandler.scala:56-59`: `ErrorHandler.Throw.attempt` has a redundant `try pass(a) catch { case NonFatal(t) => throw t }` — simplify to `a`.
  8. `ext-scalajs-react/src/main/scala/teststate/ExtScalaJsReact.scala:21-52`: 32 lines of commented-out dead `executionModalCallback` stub.
  9. `project/Build.scala:60-68, 148, 180, 220, 265, 271, 276`, `project/Lib.scala:3-6, 8, 36-47`, `project/Dependencies.scala:2, 45`, `example-selenium/.../MyTestState.scala:17-18`: duplicate `jsEnv` settings (already set by `testSettings.js`), duplicate `JSDependenciesPlugin` on `exampleReactJS`, unused `Dep.scalaJsReactMonocle`, unnecessary `byScalaVersion`/`addMacroParadisePlugin` (`GenLens` is a `def` macro, not `@Lenses`), unused `Lib.addCommandAliases` (also throws on empty varargs) & `CrossProjectExt`/`CrossProjectExtB`, unused imports in `Lib.scala`/`Dependencies.scala`, and unused `lazy val CI` in `MyTestState.scala`.

---

### 59. Test suite defects and notable coverage gaps
- **Defects in existing tests:**
  1. Duplicate uTest test names:
     - `core/shared/src/test/scala/teststate/OutputTest.scala:474, 482`: both named `"after"` (line 482 tests `checkAround`, intended `"around"`).
     - `core/shared/src/test/scala/teststate/RunnerTest.scala:320, 336`: both named `"action"` (line 336 tests skipping checks on an action).
  2. Unasserted test runs:
     - `core/shared/src/test/scala/teststate/RetryTest.scala:348, 357`: `preCondRetryGroupObsFresh` and `preCondRetrySubTestObsFresh` discard the returned `Report` without `.assert()`.
  3. Stale / assertion-free tests:
     - `dom-zipper-selenium/src/test/scala/teststate/domzipper/selenium/FastDomZipperSeleniumTest.scala:64-68, 176-180`: commented-out `"selectedOption"` test with stale `None` expectation, and `"slowOnlySameShape"` only type-checks `$.slowOnly()` without verifying runtime behavior.
- **High-value coverage gaps (directly corresponding to findings above):**
  - `ExecutionModel.scalaFuture.schedule` when `ec.execute` throws inside a delayed `TimerTask`, plus `ExecutionModel.Immediate`.
  - `Retry.Policy.fixedIntervalWithTimeout` with `now == deadline`, `timeout == Duration.Zero`, and end-to-end via `retryFnI` with a controlled clock.
  - `Retry.Scope.PostConditions` on `Action.Single`, and attempt/retry counts on permanently failing post-action observations.
  - `SubTest.skip` / `SubTest.when(false)`, `choose*` / `dsl.fail` with `.skip` / `.when(false)`, `chooseAction(_ => a1 >> a2) +> check`, `group.pmapR(f).when(guard)`, and `choosePoint.beforeAndAfter` error deduplication.
  - `Dsl.FocusOption` assertions with custom `Display[A]`, `elemChangesBy` with changing before/after `OS`, and `choose*Attempt`/`dsl.fail` contextual names.
  - `Equal.testStateEqualIndexedSeq` (`Vector`) and `Seq` (`List`) in `EqualTest.scala` (currently never exercised); `Contains.Pos`/`Neg`, `ExistenceOfAll.apply`, and multiset `elemChanges` in `CollectionAssertionsTest.scala`.
  - `editables01`/`0n`/`1n` on Jsoup/FastSelenium, `DomCollection.map` on invalid `collect01`, `DomZipperJsF.value` on `<li>`/`<progress>`, `DomZipperJsoupF.value` on `<form>`/`<select>`, `DomZipperSeleniumF.classes` with multiline/tab whitespace, invalid CSS in `matches` under `failToEither`/`failToOption`, `FastDomZipperSelenium.html(driver).parent`, and `selectedOption` on `<select size="3">` / `selectedIndex = -1` / `<select multiple>`.
  - `ExtNyaya` seeded determinism (`Settings().setSeed(...)`).

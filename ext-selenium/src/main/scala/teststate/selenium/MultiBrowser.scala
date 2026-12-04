package teststate.selenium

import java.util.concurrent.{CountDownLatch, Executors}
import org.openqa.selenium.WebDriver
import scala.concurrent.duration.Duration
import scala.concurrent.{Await, ExecutionContext, Future}
import scala.util.control.NonFatal
import teststate.selenium.Internal._
import teststate.util.Mutex

/** Creates tabs across multiple browsers.
  *
  * Note: This is mutable.
  */
trait MultiBrowser[+D <: WebDriver] extends MultiTab[D] {

  /** Closes all opened browsers.
    *
    * @param quit If true, calls `.quit()` on [[WebDriver]] which terminates the browser entirely, regardless of its state.
    *             If false, closes all managed tabs and then the root tab which, if no other tabs are open, results in
    *             the browser instance closing.
    */
  def close(quit: Boolean = true): Unit

  /** Close all tabs in all browsers that have been opened by this. */
  def closeManagedTabs(): Unit

  /** Close all root (empty) tabs in all browsers, and disassociate the browsers if they remain open.
    *
    * Caution: this will prevent associated [[Tab]] instances from focusing themselves.
    * Do not call this method if you intend to continue using associated tabs.
    */
  def closeRoot(): Unit

  def onNewDriver(f: D => Unit): this.type
  def onNewDriverWithTempTab(f: Tab[D] => Unit): this.type
  def onNewTab(f: Tab[D] => Unit): this.type

  private def onShutdown(f: => Unit): Unit =
    Runtime.getRuntime().addShutdownHook(new Thread() {
      override def run(): Unit = f
    })

  /** On JVM shutdown, calls [[close()]]. */
  def onShutdownClose(quit: Boolean = true): Unit =
    onShutdown(close(quit))

  /** On JVM shutdown, calls [[closeRoot()]]. */
  def onShutdownCloseRoot(): Unit =
    onShutdown(closeRoot())
}

object MultiBrowser {
  def apply[D <: WebDriver](newDriver: => D, growthStrategy: GrowthStrategy)
                           (implicit tabSupport: TabSupport[D]): MultiBrowser[D] =
    new MultiBrowser[D] {
      import tabSupport.TabHandle

      private val outerMutex = Mutex()

      /** Coordinates completion of per-browser `onNewDriverWithTempTab` setup for concurrent `openTab()` calls.
        *
        * Because `openTab()` releases `outerMutex` before running `onNewDriverWithTempTab`, another thread can be
        * routed to the same browser and create a `Tab` (without acquiring the browser mutex) while setup is still in
        * progress. Waiting on this gate outside `outerMutex` ensures `onNewTab` (and returning the new `Tab`) happens
        * strictly after `onNewDriverWithTempTab` finishes, without blocking `outerMutex` or other browsers.
        *
        * Tracking `owner` avoids self-deadlocking if `onNewDriverWithTempTab` itself calls `openTab()` and gets routed
        * back to the browser currently being initialised.
        */
      private final class SetupGate(val owner: Thread) {
        private val latch = new CountDownLatch(1)

        def complete(): Unit =
          latch.countDown()

        def awaitIfOtherThread(): Unit =
          if (Thread.currentThread() ne owner)
            latch.await()
      }

      private case class Browser(driver   : D,
                                 mutex    : Mutex,
                                 rootTab  : TabHandle,
                                 multiTab : MultiTab[D],
                                 tabs     : Vector[Tab[D]],
                                 setupGate: SetupGate) {
        def closeRoot(): Unit = mutex {
          implicit def d: D = driver
          tabSupport.activate(rootTab)
          tabSupport.closeActive()
        }
      }

      private var instances    : Vector[Browser] = Vector.empty
      private var onNewDriver  : D => Unit       = (doNothing1)
      private var onNewDriverT : Tab[D] => Unit  = (doNothing1)
      private var onNewTab     : Tab[D] => Unit  = (doNothing1)

      // Locks: outer
      override def onNewDriver(f: D => Unit): this.type =
        outerMutex {
          onNewDriver = onNewDriver >> f
          this
        }

      // Locks: outer
      override def onNewDriverWithTempTab(f: Tab[D] => Unit): this.type =
        outerMutex {
          onNewDriverT = onNewDriverT >> f
          this
        }

      // Locks: outer
      override def onNewTab(f: Tab[D] => Unit): this.type =
        outerMutex {
          onNewTab = onNewTab >> f
          this
        }

      // Expects outer lock
      private def createTabWithoutLocking(browserIndex: Int): Tab[D] = {
        val browser  = instances(browserIndex)
        var tab      = null: Tab[D]
        tab          = browser.multiTab.openTab().afterClosed(removeTab(browser.driver, tab))
        val browser2 = browser.copy(tabs = browser.tabs :+ tab)
        instances    = instances.updated(browserIndex, browser2)
        tab
      }

      // Locks: outer, browser
      override def openTab(): Tab[D] = {

        // Hold outer lock and be quick
        val (tab, setup, waitForSetup, onNewTabFn) = outerMutex {
          val i = growthStrategy.nextBrowser(instances.map(_.tabs.length))
          val newTabFn = onNewTab

          if (instances.indices.contains(i)) {
            // Use existing browser
            val browserIndex = i
            val browser      = instances(browserIndex)
            val tab          = createTabWithoutLocking(browserIndex)
            (tab, None, browser.setupGate, newTabFn)

          } else {
            // Start new browser
            val driver    = newDriver
            val mutex     = Mutex()
            val rootTab   = tabSupport.active()(driver)
            val multiTab  = MultiTab(driver, mutex)(tabSupport)(rootTab)
            val setupGate = if (onNewDriverT eq doNothing1) null else new SetupGate(Thread.currentThread())
            val browser   = Browser(driver, mutex, rootTab, multiTab, Vector.empty, setupGate)

            onNewDriver(driver)

            val browserIndex = instances.length
            instances = instances :+ browser

            val tab = createTabWithoutLocking(browserIndex)
            val setup =
              if (setupGate eq null) None else Some {
                val setupTab = browser.multiTab.openTab()
                val setupFn  = onNewDriverT
                // Lock browser so that no one else can use this browser before setup completes
                mutex.lock()
                () => {
                  try
                    setupFn(setupTab)
                  finally {
                    try {
                      setupTab.closeTab()
                      ()
                    } finally {
                      try
                        mutex.unlock()
                      finally
                        setupGate.complete()
                    }
                  }
                }
              }
            (tab, setup, null: SetupGate, newTabFn)
          }
        }

        try {
          // Do per-browser setup with browser lock only
          setup.foreach(_.apply())
          if (waitForSetup ne null)
            waitForSetup.awaitIfOtherThread()
          onNewTabFn(tab)
        } catch {
          case e: Throwable if NonFatal(e) || e.isInstanceOf[InterruptedException] =>
            try { tab.closeTab(); () } catch { case NonFatal(_) => () }
            throw e
        }

        tab
      }

      // Locks: outer
      private def removeTab(driver: D, tab: Tab[D]): Unit = outerMutex {
        instances.indexWhere(_.driver eq driver) match {
          case -1 =>
          case i =>
            val browser = instances(i)
            val newTabs = browser.tabs.filter(_ ne tab)
            if (newTabs.length != browser.tabs.length)
              instances = instances.updated(i, browser.copy(tabs = newTabs))
        }
      }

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

      // Locks: outer, browser, outer
      override def close(quit: Boolean = true): Unit =
        if (quit)
          foreachBrowser(true)(b => b.mutex(b.driver.quit()))
        else
          foreachBrowser(true) { b =>
            var err: Throwable = null
            try runAll(b.tabs)(t => { t.closeTab(); () })
            catch {
              case NonFatal(e) => err = e
            }
            try b.closeRoot()
            catch {
              case NonFatal(e) =>
                if (err eq null) err = e else if (err ne e) err.addSuppressed(e)
            }
            if (err ne null) throw err
          }

      // Locks: outer, browser, outer
      override def closeManagedTabs(): Unit =
        foreachBrowser(false)(b => runAll(b.tabs)(t => { t.closeTab(); () }))

      // Locks: outer, browser
      override def closeRoot(): Unit =
        foreachBrowser(true)(_.closeRoot())

      // Locks: outer. `f` is executed without any locks held.
      private def foreachBrowser(clear: Boolean)(f: Browser => Unit): Unit = {
        val bs = outerMutex {
          val copy = instances
          if (clear)
            instances = Vector.empty
          copy
        }
        par(bs)(f)
      }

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
    }
}

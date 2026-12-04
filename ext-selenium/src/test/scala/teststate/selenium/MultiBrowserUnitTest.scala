package teststate.selenium

import cats.instances.int._
import cats.instances.string._
import cats.instances.vector._
import java.util.concurrent.{CountDownLatch, TimeUnit}
import org.openqa.selenium.WebDriver
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration._
import scala.concurrent.{Await, Future, blocking}
import teststate.selenium.TestUtil._
import utest._

object MultiBrowserUnitTest extends TestSuite {

  private final class StubTabSupport extends TabSupport[WebDriver] {
    override type TabHandle = String
    private var nextId = 0
    private var current = "root"
    override def active()(implicit driver: WebDriver): String = current
    override def open(root: String)(implicit driver: WebDriver): String = {
      nextId += 1
      current = s"tab-$nextId"
      current
    }
    override def activate(tab: String)(implicit driver: WebDriver): Unit =
      current = tab
    override def closeActive()(implicit driver: WebDriver): Unit =
      current = "root"
  }

  override def tests = Tests {

    "onNewDriverFailureDoesNotRetainBrowser" - {
      implicit val ts: StubTabSupport = new StubTabSupport
      var driversCreated = 0
      var onNewDriverSuccess = 0
      var failFirst = true

      val mb = MultiBrowser({ driversCreated += 1; null: WebDriver }, GrowthStrategy.singleBrowser)
        .onNewDriver { _ =>
          if (failFirst) {
            failFirst = false
            throw new RuntimeException("init boom")
          }
          onNewDriverSuccess += 1
        }

      intercept[RuntimeException] {
        val _ = mb.openTab()
      }

      val _ = mb.openTab()
      assertEq("driversCreated", driversCreated, 2)
      assertEq("onNewDriverSuccess", onNewDriverSuccess, 1)
    }

    "onNewTabRunsAfterOnNewDriverWithTempTab" - {
      implicit val ts: StubTabSupport = new StubTabSupport
      var log = Vector.empty[String]

      val mb = MultiBrowser(null: WebDriver, GrowthStrategy.singleBrowser)
        .onNewDriverWithTempTab { t =>
          log :+= "setup.start"
          t.use(_ => log :+= "setup.use")
          log :+= "setup.end"
        }
        .onNewTab { t =>
          log :+= "onNewTab.start"
          t.use(_ => log :+= "onNewTab.use")
          log :+= "onNewTab.end"
        }

      val _ = mb.openTab()
      assertEq(
        log,
        Vector("setup.start", "setup.use", "setup.end", "onNewTab.start", "onNewTab.use", "onNewTab.end")
      )
    }

    "onNewTabExceptionDoesNotDeadlockBrowser" - {
      implicit val ts: StubTabSupport = new StubTabSupport
      var failFirst = true

      val mb = MultiBrowser(null: WebDriver, GrowthStrategy.singleBrowser)
        .onNewDriverWithTempTab(_.use(_ => ()))
        .onNewTab { _ =>
          if (failFirst) {
            failFirst = false
            throw new RuntimeException("onNewTab boom")
          }
        }

      intercept[RuntimeException] {
        val _ = mb.openTab()
      }

      val res = Await.result(Future {
        val t2 = mb.openTab()
        t2.use(_ => "ok")
      }, 2.seconds)
      assertEq(res, "ok")
    }

    "openTabDoesNotBlockOnBusyBrowser" - {
      implicit val ts: StubTabSupport = new StubTabSupport
      val mb = MultiBrowser(null: WebDriver, GrowthStrategy.singleBrowser)
      val tab1 = mb.openTab()
      val inUse = new CountDownLatch(1)
      val releaseUse = new CountDownLatch(1)

      val useFuture = Future {
        tab1.use { _ =>
          inUse.countDown()
          assert(blocking(releaseUse.await(5, TimeUnit.SECONDS)))
        }
      }

      try {
        assert(inUse.await(5, TimeUnit.SECONDS))

        val openFuture = Future {
          val tab2 = mb.openTab()
          val tab3 = mb.openTabTo("https://example.com")
          (tab2, tab3)
        }
        val (tab2, tab3) = Await.result(openFuture, 2.seconds)
        assert(tab2 ne tab1)
        assert(tab3 ne tab2)
      } finally {
        releaseUse.countDown()
      }

      Await.result(useFuture, 5.seconds)
    }

    "noAbBaDeadlockBetweenUseAndOpenTab" - {
      implicit val ts: StubTabSupport = new StubTabSupport
      val mb = MultiBrowser(null: WebDriver, GrowthStrategy.singleBrowser)
      val tab1 = mb.openTab()
      val inUse = new CountDownLatch(1)
      val openStarted = new CountDownLatch(1)

      val useFuture = Future {
        tab1.use { _ =>
          inUse.countDown()
          assert(blocking(openStarted.await(5, TimeUnit.SECONDS)))
          mb.onNewTab(_ => ())
          mb.openTab()
        }
      }

      assert(inUse.await(5, TimeUnit.SECONDS))
      val openFuture = Future {
        openStarted.countDown()
        mb.openTab()
      }

      val tabFromUse  = Await.result(useFuture, 2.seconds)
      val tabFromOpen = Await.result(openFuture, 2.seconds)
      assert(tabFromUse ne tabFromOpen)
    }

    "concurrentOpenTabWaitsForSetupWithoutBlockingOuterMutex" - {
      implicit val ts: StubTabSupport = new StubTabSupport
      val setupStarted = new CountDownLatch(1)
      val allowSetupFinish = new CountDownLatch(1)
      val secondTabRouted = new CountDownLatch(1)
      val logLock = new AnyRef
      var log = Vector.empty[String]
      def record(s: String): Unit = logLock.synchronized { log :+= s }

      val strategy = GrowthStrategy { counts =>
        if (counts.nonEmpty)
          secondTabRouted.countDown()
        GrowthStrategy.singleBrowser.nextBrowser(counts)
      }

      val mb = MultiBrowser(null: WebDriver, strategy)
        .onNewDriverWithTempTab { _ =>
          setupStarted.countDown()
          assert(blocking(allowSetupFinish.await(5, TimeUnit.SECONDS)))
          record("setup.done")
        }
        .onNewTab { _ =>
          record("onNewTab")
        }

      val t1Future = Future { mb.openTab() }
      var t2Future: Future[Tab[WebDriver]] = null

      try {
        assert(setupStarted.await(5, TimeUnit.SECONDS))

        t2Future = Future { mb.openTab() }
        assert(secondTabRouted.await(5, TimeUnit.SECONDS))

        // Verify outerMutex is not blocked while t2 waits for setup to finish
        Await.result(Future { mb.onNewDriver(_ => ()); () }, 2.seconds)
        assertEq(logLock.synchronized(log), Vector.empty[String])
      } finally {
        allowSetupFinish.countDown()
      }

      val tab1 = Await.result(t1Future, 5.seconds)
      val tab2 = Await.result(t2Future, 5.seconds)
      assert(tab1 ne tab2)
      assertEq(logLock.synchronized(log), Vector("setup.done", "onNewTab", "onNewTab"))
    }

    "nestedOpenTabInsideSetupDoesNotSelfDeadlock" - {
      implicit val ts: StubTabSupport = new StubTabSupport
      var nestedTab: Tab[WebDriver] = null
      var mb: MultiBrowser[WebDriver] = null
      mb = MultiBrowser(null: WebDriver, GrowthStrategy.singleBrowser)
        .onNewDriverWithTempTab { _ =>
          nestedTab = mb.openTab()
        }

      val tab = Await.result(Future { mb.openTab() }, 2.seconds)
      assert(nestedTab != null)
      assert(nestedTab ne tab)
    }

    "closeQuitFalseClosesAllTabsAndRootEvenWhenCloseThrows" - {
      var closedHandles = Vector.empty[String]
      val err1 = new RuntimeException("tab1 boom")
      val err2 = new RuntimeException("tab2 boom")
      val err3 = new RuntimeException("root boom")
      implicit val ts: TabSupport[WebDriver] = new TabSupport[WebDriver] {
        override type TabHandle = String
        private var nextId = 0
        private var current = "root"
        override def active()(implicit driver: WebDriver): String = current
        override def open(root: String)(implicit driver: WebDriver): String = {
          nextId += 1
          current = s"tab-$nextId"
          current
        }
        override def activate(tab: String)(implicit driver: WebDriver): Unit = current = tab
        override def closeActive()(implicit driver: WebDriver): Unit = {
          closedHandles :+= current
          if (current == "root") throw err3
          current = "root"
        }
      }

      val mb = MultiBrowser(null: WebDriver, GrowthStrategy.singleBrowser)
      val t1 = mb.openTab().afterClose(_ => throw err1)
      val t2 = mb.openTab().afterClose(_ => throw err2)
      t1.use(_ => ())
      t2.use(_ => ())

      val thrown = intercept[RuntimeException](mb.close(quit = false))
      assert(thrown eq err1)
      assertEq(thrown.getSuppressed.map(_.getMessage).toVector, Vector("tab2 boom", "root boom"))
      assertEq(closedHandles, Vector("tab-1", "tab-2", "root"))
    }

    "closeManagedTabsClosesRemainingTabsWhenOneThrows" - {
      implicit val ts: StubTabSupport = new StubTabSupport
      var log = Vector.empty[String]
      val err1 = new RuntimeException("tab1 boom")
      val mb = MultiBrowser(null: WebDriver, GrowthStrategy.singleBrowser)
      val t1 = mb.openTab().afterClose { _ => log :+= "t1"; throw err1 }
      val t2 = mb.openTab().afterClose { _ => log :+= "t2" }
      t1.use(_ => ())
      t2.use(_ => ())

      val thrown = intercept[RuntimeException](mb.closeManagedTabs())
      assert(thrown eq err1)
      assertEq(log, Vector("t1", "t2"))
    }

    "parWaitsForAllBrowsersBeforeRethrowing" - {
      val b2Finished = new java.util.concurrent.atomic.AtomicBoolean(false)
      val err1 = new RuntimeException("browser1 boom")
      val err2 = new RuntimeException("browser2 boom")
      implicit val ts: TabSupport[WebDriver] = new TabSupport[WebDriver] {
        override type TabHandle = String
        private var nextId = 0
        override def active()(implicit driver: WebDriver): String = "root"
        override def open(root: String)(implicit driver: WebDriver): String = synchronized {
          nextId += 1
          s"tab-$nextId"
        }
        override def activate(tab: String)(implicit driver: WebDriver): Unit = ()
        override def closeActive()(implicit driver: WebDriver): Unit = ()
      }

      val mb = MultiBrowser(null: WebDriver, GrowthStrategy.maxTabs(1))
      val t1 = mb.openTab().afterClose(_ => throw err1)
      val t2 = mb.openTab().afterClose { _ =>
        Thread.sleep(60)
        b2Finished.set(true)
        throw err2
      }
      t1.use(_ => ())
      t2.use(_ => ())

      val thrown = intercept[RuntimeException](mb.close(quit = false))
      assert(b2Finished.get())
      assert(thrown eq err1)
      assertEq(thrown.getSuppressed.map(_.getMessage).toVector, Vector("browser2 boom"))
    }

  }
}

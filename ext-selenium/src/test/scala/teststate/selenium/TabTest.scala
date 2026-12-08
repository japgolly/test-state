package teststate.selenium

import cats.instances.string._
import cats.instances.vector._
import java.util.concurrent.{CountDownLatch, TimeUnit}
import org.openqa.selenium.WebDriver
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration._
import scala.concurrent.{Await, Future, blocking}
import teststate.selenium.TestUtil._
import teststate.typeclass.ExecutionModel
import teststate.util.Mutex
import utest._

object TabTest extends TestSuite {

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

  private def newTab(): Tab[WebDriver] = {
    val ts = new StubTabSupport
    Tab(null: WebDriver, Mutex(), ts)("root")
  }

  private def aroundMod(label: String, append: String => Unit): Tab.ProcMod =
    new Tab.ProcMod {
      override def apply[F[_], A](proc: () => F[A])(implicit EM: ExecutionModel[F]): () => F[A] = () => {
        append(s"$label.before")
        EM.map(proc()) { a =>
          append(s"$label.after")
          a
        }
      }
    }

  override def tests = Tests {

    "afterFirstUseOrder" - {
      var log = Vector.empty[String]
      val t = newTab()
        .beforeFirstUse(_ => log :+= "beforeFirst")
        .afterFirstUse(_ => log :+= "afterFirst")
        .beforeEachUse(_ => log :+= "beforeEach")
        .afterEachUse(_ => log :+= "afterEach")

      t.use(_ => log :+= "use1")
      t.use(_ => log :+= "use2")

      assertEq(
        log,
        Vector(
          "beforeFirst", "beforeEach", "use1", "afterEach", "afterFirst",
          "beforeEach", "use2", "afterEach"
        )
      )
    }

    "aroundFirstUseWrapsFirstUse" - {
      var log = Vector.empty[String]
      val t = newTab()
        .aroundFirstUse(_ => aroundMod("aroundFirst", log :+= _))
        .aroundEachUse(_ => aroundMod("aroundEach", log :+= _))

      t.use(_ => log :+= "use1")
      t.use(_ => log :+= "use2")

      assertEq(
        log,
        Vector(
          "aroundFirst.before", "aroundEach.before", "use1", "aroundEach.after", "aroundFirst.after",
          "aroundEach.before", "use2", "aroundEach.after"
        )
      )
    }

    "useMOrderWithFuture" - {
      implicit val em: ExecutionModel[Future] = ExecutionModel.scalaFuture
      var log = Vector.empty[String]
      def record(s: String): Unit = synchronized { log :+= s }

      val t = newTab()
        .beforeFirstUse(_ => record("beforeFirst"))
        .afterFirstUse(_ => record("afterFirst"))
        .beforeEachUse(_ => record("beforeEach"))
        .afterEachUse(_ => record("afterEach"))

      val f1 = t.useM(_ => Future { Thread.sleep(20); record("useM1") }, 5.seconds, 5.millis)
      Await.result(f1, 5.seconds)

      val f2 = t.useM(_ => Future { Thread.sleep(20); record("useM2") }, 5.seconds, 5.millis)
      Await.result(f2, 5.seconds)

      assertEq(
        log,
        Vector(
          "beforeFirst", "beforeEach", "useM1", "afterEach", "afterFirst",
          "beforeEach", "useM2", "afterEach"
        )
      )
    }

    "callbackRegistrationDoesNotBlockOnBrowserMutex" - {
      val mutex = Mutex()
      val ts = new StubTabSupport
      val tab1 = Tab(null: WebDriver, mutex, ts)("root")
      val tab2 = Tab(null: WebDriver, mutex, ts)("root")
      val inUse = new CountDownLatch(1)
      val releaseUse = new CountDownLatch(1)
      var log = Vector.empty[String]
      def record(s: String): Unit = synchronized { log :+= s }

      val useFuture = Future {
        tab1.use { _ =>
          inUse.countDown()
          assert(blocking(releaseUse.await(5, TimeUnit.SECONDS)))
        }
      }

      try {
        assert(inUse.await(5, TimeUnit.SECONDS))

        val regFuture = Future {
          tab2
            .beforeFirstUse(_ => record("beforeFirst"))
            .afterFirstUse(_ => record("afterFirst"))
            .beforeEachUse(_ => record("beforeEach"))
            .afterEachUse(_ => record("afterEach"))
            .beforeClose(_ => record("beforeClose"))
            .afterClose(_ => record("afterClose"))
            .afterClosed(record("afterClosed"))
          ()
        }
        Await.result(regFuture, 2.seconds)
      } finally {
        releaseUse.countDown()
      }

      Await.result(useFuture, 5.seconds)

      tab2.use(_ => record("use"))
      assert(tab2.closeTab())
      assertEq(
        log,
        Vector("beforeFirst", "beforeEach", "use", "afterEach", "afterFirst", "beforeClose", "afterClose", "afterClosed")
      )
    }

    "closeTabRunsCleanupWhenBeforeCloseThrows" - {
      var log = Vector.empty[String]
      val ts = new TabSupport[WebDriver] {
        override type TabHandle = String
        override def active()(implicit driver: WebDriver): String = "root"
        override def open(root: String)(implicit driver: WebDriver): String = "tab-1"
        override def activate(tab: String)(implicit driver: WebDriver): Unit = ()
        override def closeActive()(implicit driver: WebDriver): Unit = log :+= "closeActive"
      }
      val boom = new RuntimeException("beforeClose boom")
      val t = Tab(null: WebDriver, Mutex(), ts)("root")
        .beforeClose { _ => log :+= "beforeClose"; throw boom }
        .afterClose(_ => log :+= "afterClose")
        .afterClosed(log :+= "afterClosed")

      t.use(_ => ())
      val err = intercept[RuntimeException] { t.closeTab(); () }
      assert(err eq boom)
      assertEq(log, Vector("beforeClose", "closeActive", "afterClose", "afterClosed"))
      assert(!t.closeTab())
      intercept[TabAlreadyClosed](t.use(_ => ()))
    }

    "closeTabRunsCleanupWhenCloseActiveThrows" - {
      var log = Vector.empty[String]
      val boom = new RuntimeException("closeActive boom")
      val ts = new TabSupport[WebDriver] {
        override type TabHandle = String
        override def active()(implicit driver: WebDriver): String = "root"
        override def open(root: String)(implicit driver: WebDriver): String = "tab-1"
        override def activate(tab: String)(implicit driver: WebDriver): Unit = ()
        override def closeActive()(implicit driver: WebDriver): Unit = {
          log :+= "closeActive"
          throw boom
        }
      }
      val t = Tab(null: WebDriver, Mutex(), ts)("root")
        .afterClose(_ => log :+= "afterClose")
        .afterClosed(log :+= "afterClosed")

      t.use(_ => ())
      val err = intercept[RuntimeException] { t.closeTab(); () }
      assert(err eq boom)
      assertEq(log, Vector("closeActive", "afterClose", "afterClosed"))
      assert(!t.closeTab())
    }

    "closeTabRunsAfterClosedAndSuppressesWhenAfterCloseThrows" - {
      var log = Vector.empty[String]
      val err1 = new RuntimeException("afterClose boom")
      val err2 = new RuntimeException("afterClosed boom")
      val t = newTab()
        .afterClose { _ => log :+= "afterClose"; throw err1 }
        .afterClosed { log :+= "afterClosed"; throw err2 }

      t.use(_ => ())
      val thrown = intercept[RuntimeException] { t.closeTab(); () }
      assert(thrown eq err1)
      assertEq(thrown.getSuppressed.map(_.getMessage).toVector, Vector("afterClosed boom"))
      assertEq(log, Vector("afterClose", "afterClosed"))
      assert(!t.closeTab())
    }

    "aroundFirstUseAfterCloseThrows" - {
      val t = newTab()
      assert(t.closeTab())
      intercept[TabAlreadyClosed](t.beforeFirstUse(_ => ()))
    }

  }
}

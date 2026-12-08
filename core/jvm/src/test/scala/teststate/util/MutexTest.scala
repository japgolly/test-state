package teststate.util

import cats.instances.int._
import cats.instances.string._
import japgolly.microlibs.testutil.TestUtil._
import java.time.Instant
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import java.util.concurrent.{CountDownLatch, ForkJoinPool, ForkJoinWorkerThread, TimeUnit}
import scala.collection.mutable.ListBuffer
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration._
import scala.concurrent.{Await, BlockContext, CanAwait, ExecutionContext, Future, Promise, blocking}
import teststate.data._
import teststate.typeclass.{ErrorHandler, ExecutionModel}
import utest._

object MutexTest extends TestSuite {

  private def canAcquireFromAnotherThread(m: Mutex, wait: Duration = 10.millis): Boolean =
    Await.result(Future {
      val acquired = m.tryLock(wait)
      if (acquired) m.unlock()
      acquired
    }, 2.seconds)

  private final class SpawnedThread[A](val thread: Thread, val future: Future[A]) {
    def result(timeout: Duration = 2.seconds): A =
      Await.result(future, timeout)
  }

  private def startThread[A](body: => A): SpawnedThread[A] = {
    val p = Promise[A]()
    val t = new Thread(new Runnable {
      override def run(): Unit = {
        try p.success(body)
        catch { case e: Throwable => p.failure(e) }
        ()
      }
    })
    t.start()
    new SpawnedThread(t, p.future)
  }

  private def joinThreads(threads: Seq[SpawnedThread[_]], failed: Boolean): Unit = {
    if (failed)
      threads.foreach(_.thread.interrupt())
    threads.foreach(_.thread.join(2000))
    val stillAlive = threads.filter(_.thread.isAlive)
    if (stillAlive.nonEmpty) {
      stillAlive.foreach(_.thread.interrupt())
      stillAlive.foreach(_.thread.join(2000))
    }
    if (!failed)
      assert(stillAlive.isEmpty)
  }

  private def withThread[A, B](body: => A)(use: SpawnedThread[A] => B): B = {
    val spawned = startThread(body)
    var failed = true
    try {
      val res = use(spawned)
      failed = false
      res
    } finally
      joinThreads(List(spawned), failed)
  }

  private def withThreads[A, B](n: Int)(body: => A)(use: Vector[SpawnedThread[A]] => B): B = {
    val threads = Vector.fill(n)(startThread(body))
    var failed = true
    try {
      val res = use(threads)
      failed = false
      res
    } finally
      joinThreads(threads, failed)
  }

  private def withHeldLock[A](m: Mutex)(use: (() => Unit) => A): A = {
    val locked = new CountDownLatch(1)
    val release = new CountDownLatch(1)
    val released = new CountDownLatch(1)
    withThread {
      m.lock()
      try {
        locked.countDown()
        if (release.await(5, TimeUnit.SECONDS)) ()
      } finally {
        m.unlock()
        released.countDown()
      }
    } { holder =>
      try {
        assert(locked.await(5, TimeUnit.SECONDS))
        val unlockAndAwait: () => Unit = () => {
          release.countDown()
          assert(released.await(5, TimeUnit.SECONDS))
        }
        use(unlockAndAwait)
      } finally {
        release.countDown()
        holder.result(5.seconds)
      }
    }
  }

  private def awaitThreadWaiting(t: Thread): Unit = {
    val deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(2)
    while (t.getState != Thread.State.WAITING && t.getState != Thread.State.TIMED_WAITING && System.nanoTime() < deadline)
      Thread.sleep(1)
  }

  private def customIdEm(nowFn: => Instant, onSchedule: Instant => Unit): ExecutionModel[Id] =
    new ExecutionModel[Id] {
      override def point[A](a: => A): A = a
      override def pure[A](a: A): A = a
      override def map[A, B](a: A)(f: A => B): B = f(a)
      override def flatMap[A, B](a: A)(f: A => B): B = f(a)
      override def tailrec[A, B](a: A)(rec: A => A Or B): B = ExecutionModel.Immediate.tailrec[A, B](a)(rec)
      override def tailrecA[A](a: A)(stop: A => Boolean)(rec: A => A): A = ExecutionModel.Immediate.tailrecA[A](a)(stop)(rec)
      override def recover[E, A](f: => Failure[E] Or A)(implicit attempt: ErrorHandler[E]): Failure[E] Or A = attempt.recover(f, Left(_))
      override def attempt[A](f: => A): Throwable Or A = try Right(f) catch { case t: Throwable => Left(t) }
      override def now: Instant = nowFn
      override def doFinally[A, B](main: => A, last: => B): A = try main finally { last; () }
      override def schedule[A](task: => A, startAt: Instant): A = {
        onSchedule(startAt)
        task
      }
    }

  override def tests = Tests {

    "lockAndUnlock" - {
      "unlockWhenNotLockedThrows" - {
        val m = Mutex()
        intercept[IllegalMonitorStateException](m.unlock())
        ()
      }

      "doubleUnlockThrows" - {
        val m = Mutex()
        m.lock()
        m.unlock()
        intercept[IllegalMonitorStateException](m.unlock())
        ()
      }

      "unlockFromWrongThreadThrowsAndKeepsLock" - {
        val m = Mutex()
        m.lock()
        try {
          Await.result(Future {
            intercept[IllegalMonitorStateException](m.unlock())
            assert(!m.tryLock(10.millis))
          }, 2.seconds)
        } finally
          m.unlock()

        assert(canAcquireFromAnotherThread(m))
      }

      "reentrantLockAndUnlock" - {
        val m = Mutex()
        m.lock()
        m.lock()
        m.unlock()
        assert(!canAcquireFromAnotherThread(m))
        m.unlock()
        assert(canAcquireFromAnotherThread(m))
      }

      "reentrantLockDeep" - {
        val m = Mutex()
        m.lock()
        m.lock()
        m.lock()
        m.unlock()
        assert(!canAcquireFromAnotherThread(m))
        m.unlock()
        assert(!canAcquireFromAnotherThread(m))
        m.unlock()
        assert(canAcquireFromAnotherThread(m))
        intercept[IllegalMonitorStateException](m.unlock())
        ()
      }

      "lockBlocksUntilUnlocked" - {
        val m = Mutex()
        val waiterStarted = new CountDownLatch(1)
        val waiterAcquired = new CountDownLatch(1)

        m.lock()
        var unlocked = false
        def ensureUnlocked(): Unit =
          if (!unlocked) {
            unlocked = true
            m.unlock()
          }

        try {
          withThread {
            waiterStarted.countDown()
            m.lock()
            try {
              waiterAcquired.countDown()
            } finally
              m.unlock()
          } { waiter =>
            assert(waiterStarted.await(2, TimeUnit.SECONDS))
            assert(!waiterAcquired.await(30, TimeUnit.MILLISECONDS))

            ensureUnlocked()
            assert(waiterAcquired.await(2, TimeUnit.SECONDS))
            waiter.result()
          }
        } finally
          ensureUnlocked()

        assert(canAcquireFromAnotherThread(m))
      }

      "lockInterruptible" - {
        val m = Mutex()
        val started = new CountDownLatch(1)
        m.lock()
        try {
          withThread {
            started.countDown()
            try {
              m.lock()
              m.unlock()
              false
            } catch {
              case _: InterruptedException => true
            }
          } { waiter =>
            assert(started.await(2, TimeUnit.SECONDS))
            awaitThreadWaiting(waiter.thread)
            waiter.thread.interrupt()

            assert(waiter.result())
            assert(!canAcquireFromAnotherThread(m))
          }
        } finally
          m.unlock()

        assert(canAcquireFromAnotherThread(m))
      }

      "mutualExclusion" - {
        val m = Mutex()
        val threads = 8
        val iterations = 200
        val start = new CountDownLatch(1)
        val active = new AtomicInteger(0)
        val maxActive = new AtomicInteger(0)
        var counter = 0

        withThreads(threads) {
          assert(start.await(5, TimeUnit.SECONDS))
          var i = 0
          while (i < iterations) {
            m.lock()
            try {
              val cur = active.incrementAndGet()
              maxActive.accumulateAndGet(cur, math.max)
              val next = counter + 1
              Thread.`yield`()
              counter = next
              active.decrementAndGet()
              ()
            } finally
              m.unlock()
            i += 1
          }
        } { runners =>
          start.countDown()
          runners.foreach(_.result(10.seconds))
        }

        assertEq(maxActive.get(), 1)
        assertEq(counter, threads * iterations)
        assert(canAcquireFromAnotherThread(m))
      }
    }

    "tryLock" - {
      "whenFreeSucceedsAndLocks" - {
        val m = Mutex()
        val durations = List(Duration.Zero, -10.millis, 500.micros, 50.millis, Duration.Inf)
        for (d <- durations) {
          assert(m.tryLock(d))
          try {
            assert(!canAcquireFromAnotherThread(m))
          } finally
            m.unlock()
        }
        assert(canAcquireFromAnotherThread(m))
      }

      "nonFiniteNonPositiveWhenFreeReturnsFalse" - {
        val m = Mutex()
        assert(!m.tryLock(Duration.MinusInf))
        assert(!m.tryLock(Duration.Undefined))
        assert(canAcquireFromAnotherThread(m))
      }

      "whenHeldReturnsFalse" - {
        val m = Mutex()
        m.lock()
        try {
          val results = Await.result(Future {
            List(
              m.tryLock(Duration.Zero),
              m.tryLock(-10.millis),
              m.tryLock(500.micros),
              m.tryLock(25.millis),
              m.tryLock(Duration.MinusInf),
              m.tryLock(Duration.Undefined),
            )
          }, 2.seconds)
          assert(results.forall(!_))
        } finally
          m.unlock()

        assert(canAcquireFromAnotherThread(m))
      }

      "reentrant" - {
        val m = Mutex()
        m.lock()
        assert(m.tryLock(Duration.Zero))
        assert(m.tryLock(Duration.MinusInf))
        assert(m.tryLock(Duration.Undefined))
        m.unlock()
        assert(!canAcquireFromAnotherThread(m))
        m.unlock()
        assert(!canAcquireFromAnotherThread(m))
        m.unlock()
        assert(!canAcquireFromAnotherThread(m))
        m.unlock()
        assert(canAcquireFromAnotherThread(m))

        assert(m.tryLock(Duration.Zero))
        assert(m.tryLock(Duration.Zero))
        m.lock()
        m.unlock()
        assert(!canAcquireFromAnotherThread(m))
        m.unlock()
        assert(!canAcquireFromAnotherThread(m))
        m.unlock()
        assert(canAcquireFromAnotherThread(m))
      }

      "succeedsWhenReleasedBeforeTimeout" - {
        val m = Mutex()
        val waiterStarted = new CountDownLatch(1)
        m.lock()
        var unlocked = false
        def ensureUnlocked(): Unit =
          if (!unlocked) {
            unlocked = true
            m.unlock()
          }

        try {
          withThread {
            waiterStarted.countDown()
            val acquired = m.tryLock(2.seconds)
            if (acquired) m.unlock()
            acquired
          } { waiter =>
            assert(waiterStarted.await(2, TimeUnit.SECONDS))
            awaitThreadWaiting(waiter.thread)
            ensureUnlocked()

            assert(waiter.result())
          }
        } finally
          ensureUnlocked()

        assert(canAcquireFromAnotherThread(m))
      }

      "durationInfBlocksUntilUnlocked" - {
        val m = Mutex()
        val waiterStarted = new CountDownLatch(1)
        val waiterAcquired = new CountDownLatch(1)
        m.lock()
        var unlocked = false
        def ensureUnlocked(): Unit =
          if (!unlocked) {
            unlocked = true
            m.unlock()
          }

        try {
          withThread {
            waiterStarted.countDown()
            val acquired = m.tryLock(Duration.Inf)
            try {
              if (acquired) waiterAcquired.countDown()
              acquired
            } finally {
              if (acquired) m.unlock()
            }
          } { waiter =>
            assert(waiterStarted.await(2, TimeUnit.SECONDS))
            awaitThreadWaiting(waiter.thread)
            assert(!waiterAcquired.await(30, TimeUnit.MILLISECONDS))

            ensureUnlocked()
            assert(waiter.result())
          }
        } finally
          ensureUnlocked()

        assert(canAcquireFromAnotherThread(m))
      }

      "interruptible" - {
        val m = Mutex()
        val started = new CountDownLatch(1)
        m.lock()
        try {
          withThread {
            started.countDown()
            try {
              val ok = m.tryLock(5.seconds)
              if (ok) m.unlock()
              false
            } catch {
              case _: InterruptedException => true
            }
          } { waiter =>
            assert(started.await(2, TimeUnit.SECONDS))
            awaitThreadWaiting(waiter.thread)
            waiter.thread.interrupt()

            assert(waiter.result())
            assert(!canAcquireFromAnotherThread(m))
          }
        } finally
          m.unlock()

        assert(canAcquireFromAnotherThread(m))
      }

      "durationInfInterruptible" - {
        val m = Mutex()
        val started = new CountDownLatch(1)
        m.lock()
        try {
          withThread {
            started.countDown()
            try {
              val ok = m.tryLock(Duration.Inf)
              if (ok) m.unlock()
              false
            } catch {
              case _: InterruptedException => true
            }
          } { waiter =>
            assert(started.await(2, TimeUnit.SECONDS))
            awaitThreadWaiting(waiter.thread)
            waiter.thread.interrupt()

            assert(waiter.result())
            assert(!canAcquireFromAnotherThread(m))
          }
        } finally
          m.unlock()

        assert(canAcquireFromAnotherThread(m))
      }
    }

    "apply" - {
      "returnsValueAndUnlocks" - {
        val m = Mutex()
        val res = m {
          assert(!canAcquireFromAnotherThread(m))
          "hello"
        }
        assertEq(res, "hello")
        assert(canAcquireFromAnotherThread(m))
      }

      "unlocksOnException" - {
        val m = Mutex()
        val ex = intercept[RuntimeException] {
          m[Unit] {
            assert(!canAcquireFromAnotherThread(m))
            throw new RuntimeException("boom")
          }
        }
        assertEq(ex.getMessage, "boom")
        assert(canAcquireFromAnotherThread(m))
      }

      "reentrant" - {
        val m = Mutex()
        val res = m {
          val inner = m {
            assert(!canAcquireFromAnotherThread(m))
            21
          }
          assert(!canAcquireFromAnotherThread(m))
          inner * 2
        }
        assertEq(res, 42)
        assert(canAcquireFromAnotherThread(m))
      }

      "reentrantInnerThrowsCaughtByOuter" - {
        val m = Mutex()
        val res = m {
          val caught =
            try {
              m[String](throw new IllegalStateException("inner"))
            } catch {
              case e: IllegalStateException => e.getMessage
            }
          assert(!canAcquireFromAnotherThread(m))
          caught
        }
        assertEq(res, "inner")
        assert(canAcquireFromAnotherThread(m))
      }

      "reentrantInnerThrowsPropagatesAndUnlocksAll" - {
        val m = Mutex()
        val ex = intercept[IllegalStateException] {
          m[Unit] {
            m[Unit] {
              throw new IllegalStateException("deep boom")
            }
          }
        }
        assertEq(ex.getMessage, "deep boom")
        assert(canAcquireFromAnotherThread(m))
      }

      "mutualExclusion" - {
        val m = Mutex()
        val threads = 8
        val iterations = 200
        val start = new CountDownLatch(1)
        val active = new AtomicInteger(0)
        val maxActive = new AtomicInteger(0)
        var counter = 0

        withThreads(threads) {
          assert(start.await(5, TimeUnit.SECONDS))
          var i = 0
          while (i < iterations) {
            m {
              val cur = active.incrementAndGet()
              maxActive.accumulateAndGet(cur, math.max)
              val next = counter + 1
              Thread.`yield`()
              counter = next
              active.decrementAndGet()
              ()
            }
            i += 1
          }
        } { runners =>
          start.countDown()
          runners.foreach(_.result(10.seconds))
        }

        assertEq(maxActive.get(), 1)
        assertEq(counter, threads * iterations)
        assert(canAcquireFromAnotherThread(m))
      }
    }

    "monadic" - {
      "immediateSuccessAndUnlock" - {
        implicit val em: ExecutionModel[Id] = ExecutionModel.Immediate
        val m = Mutex()
        val res = m.monadic[Id, Int]({
          assert(!canAcquireFromAnotherThread(m))
          123
        }, 10.millis, 5.millis)
        assertEq(res, 123)
        assert(canAcquireFromAnotherThread(m))
      }

      "immediateUnlocksOnException" - {
        implicit val em: ExecutionModel[Id] = ExecutionModel.Immediate
        val m = Mutex()
        val ex = intercept[RuntimeException] {
          m.monadic[Id, Unit](throw new RuntimeException("immediate boom"), 10.millis, 5.millis)
        }
        assertEq(ex.getMessage, "immediate boom")
        assert(canAcquireFromAnotherThread(m))
      }

      "immediateReentersExistingLock" - {
        implicit val em: ExecutionModel[Id] = ExecutionModel.Immediate
        val m = Mutex()
        m.lock()
        try {
          val res = m.monadic[Id, Int](42, Duration.Zero, Duration.Zero)
          assertEq(res, 42)
          assert(!canAcquireFromAnotherThread(m))
        } finally
          m.unlock()

        assert(canAcquireFromAnotherThread(m))
      }

      "immediateIgnoresNonFiniteDurationsAndBlocksUntilReleased" - {
        implicit val em: ExecutionModel[Id] = ExecutionModel.Immediate
        val m = Mutex()

        withHeldLock(m) { unlockHolder =>
          val waiterStarted = new CountDownLatch(1)
          withThread {
            waiterStarted.countDown()
            m.monadic[Id, Int](51, Duration.MinusInf, Duration.Undefined)
          } { waiter =>
            assert(waiterStarted.await(2, TimeUnit.SECONDS))
            awaitThreadWaiting(waiter.thread)
            unlockHolder()
            assertEq(waiter.result(), 51)
          }
        }

        assert(canAcquireFromAnotherThread(m))
      }

      "monadicUnlocksAcrossThreads" - {
        implicit val em: ExecutionModel[Future] = ExecutionModel.scalaFuture
        val m = Mutex()
        val res = Await.result(
          m.monadic(Future { Thread.sleep(20); 42 }, 2.seconds, 5.millis),
          2.seconds
        )
        assertEq(res, 42)
        assert(m.tryLock(10.millis))
        m.unlock()
      }

      "foreignUnlockDuringMonadicThrowsAndKeepsLock" - {
        implicit val em: ExecutionModel[Future] = ExecutionModel.scalaFuture
        val m = Mutex()
        val acquired = new CountDownLatch(1)
        val release = new CountDownLatch(1)

        val f = m.monadic(
          Future {
            acquired.countDown()
            assert(blocking(release.await(5, TimeUnit.SECONDS)))
            123
          },
          2.seconds,
          5.millis
        )

        try {
          assert(acquired.await(5, TimeUnit.SECONDS))
          intercept[IllegalMonitorStateException](m.unlock())
          assert(!m.tryLock(10.millis))
        } finally {
          release.countDown()
        }

        assertEq(Await.result(f, 2.seconds), 123)
        assert(m.tryLock(10.millis))
        m.unlock()
      }

      "sameThreadCannotUnlockOrReenterMonadicToken" - {
        val m = Mutex()
        implicit val em: ExecutionModel[Id] = customIdEm(Instant.now(), _ => ())
        val res = m.monadic[Id, Int]({
          assert(!m.tryLock(Duration.Zero))
          intercept[IllegalMonitorStateException](m.unlock())
          7
        }, Duration.Zero, Duration.Zero)
        assertEq(res, 7)
        assert(canAcquireFromAnotherThread(m))
      }

      "monadicDoesNotReenterThreadLockAcrossThreads" - {
        val directEc = new ExecutionContext {
          override def execute(runnable: Runnable): Unit = runnable.run()
          override def reportFailure(cause: Throwable): Unit = throw cause
        }
        val directEm = ExecutionModel.scalaFuture(directEc)
        val m = Mutex()

        val mf = Await.result(Future {
          m.lock()
          try
            m.monadic(Future { Thread.sleep(20); 77 }(global), 10.millis, 5.millis)(directEm)
          finally
            m.unlock()
        }(global), 2.seconds)

        assertEq(Await.result(mf, 2.seconds), 77)
        assert(m.tryLock(10.millis))
        m.unlock()
      }

      "futureUnlocksOnFailedFuture" - {
        implicit val em: ExecutionModel[Future] = ExecutionModel.scalaFuture
        val m = Mutex()
        val ex = intercept[RuntimeException] {
          Await.result(
            m.monadic[Future, Unit](Future { Thread.sleep(10); throw new RuntimeException("async boom") }, 2.seconds, 5.millis),
            2.seconds
          )
        }
        assertEq(ex.getMessage, "async boom")
        assert(canAcquireFromAnotherThread(m))
      }

      "futureUnlocksOnSyncException" - {
        implicit val em: ExecutionModel[Future] = ExecutionModel.scalaFuture
        val m = Mutex()
        val ex = intercept[RuntimeException] {
          Await.result(
            m.monadic[Future, Unit](throw new RuntimeException("sync boom"), 2.seconds, 5.millis),
            2.seconds
          )
        }
        assertEq(ex.getMessage, "sync boom")
        assert(canAcquireFromAnotherThread(m))
      }

      "futureWaitsAndAcquiresOnRelease" - {
        implicit val em: ExecutionModel[Future] = ExecutionModel.scalaFuture
        val m = Mutex()

        withHeldLock(m) { unlockHolder =>
          val fut = m.monadic(Future(77), 2.seconds, 10.millis)
          Thread.sleep(30)
          assert(!fut.isCompleted)
          unlockHolder()
          assertEq(Await.result(fut, 2.seconds), 77)
        }

        assert(canAcquireFromAnotherThread(m))
      }

      "futureWaitInfAcquiresOnRelease" - {
        implicit val em: ExecutionModel[Future] = ExecutionModel.scalaFuture
        val m = Mutex()

        withHeldLock(m) { unlockHolder =>
          val fut = m.monadic(Future(66), Duration.Inf, Duration.Inf)
          Thread.sleep(30)
          assert(!fut.isCompleted)
          unlockHolder()
          assertEq(Await.result(fut, 2.seconds), 66)
        }

        assert(canAcquireFromAnotherThread(m))
      }

      "futureRetriesUntilUnlocked" - {
        implicit val em: ExecutionModel[Future] = ExecutionModel.scalaFuture
        val m = Mutex()

        withHeldLock(m) { unlockHolder =>
          val fut = m.monadic(Future(88), 10.millis, 10.millis)
          Thread.sleep(50)
          assert(!fut.isCompleted)
          unlockHolder()
          assertEq(Await.result(fut, 2.seconds), 88)
        }

        assert(canAcquireFromAnotherThread(m))
      }

      "futureMutualExclusion" - {
        implicit val em: ExecutionModel[Future] = ExecutionModel.scalaFuture
        val m = Mutex()
        val tasks = 12
        val active = new AtomicInteger(0)
        val maxActive = new AtomicInteger(0)
        var counter = 0

        val futs = (1 to tasks).map { i =>
          m.monadic(Future {
            val cur = active.incrementAndGet()
            maxActive.accumulateAndGet(cur, math.max)
            val next = counter + 1
            Thread.sleep(5)
            counter = next
            active.decrementAndGet()
            i
          }, 20.millis, 5.millis)
        }

        val results = Await.result(Future.sequence(futs), 10.seconds)
        assertEq(results.sum, (1 to tasks).sum)
        assertEq(maxActive.get(), 1)
        assertEq(counter, tasks)
        assert(canAcquireFromAnotherThread(m))
      }

      "nonFiniteAndZeroDurations" - {
        implicit val em: ExecutionModel[Future] = ExecutionModel.scalaFuture
        val m = Mutex()
        val res = Await.result(m.monadic(Future.successful(5), Duration.Inf, Duration.Inf), 2.seconds)
        assertEq(res, 5)
        assert(canAcquireFromAnotherThread(m))
      }

      "evaluatesMaLazilyAndSchedulesRetryWithNanosPrecision" - {
        def runWithRetry(retry: Duration, expectedNanos: Long): Unit = {
          val m = Mutex()
          withHeldLock(m) { unlockHolder =>
            val fixedNow = Instant.ofEpochSecond(1000L, 123456L)
            val scheduledInstants = ListBuffer.empty[Instant]
            var evalCount = 0

            implicit val em: ExecutionModel[Id] = customIdEm(fixedNow, { startAt =>
              scheduledInstants += startAt
              assertEq(evalCount, 0)
              if (scheduledInstants.size == 2)
                unlockHolder()
            })

            val res = m.monadic[Id, Int]({
              evalCount += 1
              55
            }, Duration.Zero, retry)
            assertEq(res, 55)
            assertEq(evalCount, 1)
            assertEq(scheduledInstants.size, 2)
            assert(scheduledInstants.forall(_ == fixedNow.plusNanos(expectedNanos)))
          }
          assert(canAcquireFromAnotherThread(m))
        }

        "subMillis" - runWithRetry(500.micros, 500000L)
        "millis" - runWithRetry(250.millis, 250000000L)
        "zero" - runWithRetry(Duration.Zero, 0L)
        "negativeFinite" - runWithRetry(-10.millis, 0L)
        "inf" - runWithRetry(Duration.Inf, 0L)
        "minusInf" - runWithRetry(Duration.MinusInf, 0L)
        "undefined" - runWithRetry(Duration.Undefined, 0L)
      }

      "monadicRetryIsStackSafe" - {
        val m = Mutex()
        withHeldLock(m) { unlockHolder =>
          var retries = 0
          implicit val em: ExecutionModel[Id] = customIdEm(Instant.now(), { _ =>
            retries += 1
            if (retries == 15000)
              unlockHolder()
          })

          val res = m.monadic[Id, Int](99, Duration.Zero, Duration.Zero)
          assertEq(res, 99)
          assertEq(retries, 15000)
        }
        assert(canAcquireFromAnotherThread(m))
      }

      "cancelAfterAcquireReleasesLock" - {
        final class Cancelable[A](val run: AtomicBoolean => Option[A])

        implicit val cancelableEm: ExecutionModel[Cancelable] = new ExecutionModel[Cancelable] {
          override def point[A](a: => A): Cancelable[A] =
            new Cancelable(_ => Some(a))
          override def pure[A](a: A): Cancelable[A] =
            new Cancelable(_ => Some(a))
          override def map[A, B](fa: Cancelable[A])(f: A => B): Cancelable[B] =
            new Cancelable(canceled => fa.run(canceled).flatMap(a => if (canceled.get()) None else Some(f(a))))
          override def flatMap[A, B](fa: Cancelable[A])(f: A => Cancelable[B]): Cancelable[B] =
            new Cancelable(canceled => fa.run(canceled).flatMap(a => if (canceled.get()) None else f(a).run(canceled)))
          override def tailrec[A, B](a: A)(rec: A => Cancelable[A Or B]): Cancelable[B] =
            new Cancelable(canceled => {
              var cur: Option[A Or B] = Some(Left(a))
              var done: Option[B] = null
              while (done eq null) {
                cur match {
                  case None =>
                    done = None
                  case Some(Right(b)) =>
                    done = Some(b)
                  case Some(Left(next)) =>
                    if (canceled.get())
                      done = None
                    else
                      cur = rec(next).run(canceled)
                }
              }
              done
            })
          override def tailrecA[A](a: A)(stop: A => Boolean)(rec: A => Cancelable[A]): Cancelable[A] =
            throw new UnsupportedOperationException
          override def recover[E, A](f: => Cancelable[Failure[E] Or A])(implicit attempt: ErrorHandler[E]): Cancelable[Failure[E] Or A] =
            throw new UnsupportedOperationException
          override def attempt[A](f: => Cancelable[A]) =
            throw new UnsupportedOperationException
          override def now: Cancelable[Instant] =
            point(Instant.now())
          override def schedule[A](task: => Cancelable[A], startAt: Instant): Cancelable[A] =
            new Cancelable(canceled => if (canceled.get()) None else task.run(canceled))
          override def doFinally[A, B](main: => Cancelable[A], last: => Cancelable[B]): Cancelable[A] =
            new Cancelable(canceled => {
              try main.run(canceled)
              finally {
                last.run(new AtomicBoolean(false))
                ()
              }
            })
        }

        val m = Mutex()
        val canceled = new AtomicBoolean(false)
        val maRan = new AtomicBoolean(false)
        val effect = m.monadic[Cancelable, Int](
          new Cancelable(_ => { maRan.set(true); Some(42) }),
          2.seconds,
          5.millis
        )

        withHeldLock(m) { unlockHolder =>
          val waiterStarted = new CountDownLatch(1)
          withThread {
            waiterStarted.countDown()
            effect.run(canceled)
          } { waiter =>
            assert(waiterStarted.await(2, TimeUnit.SECONDS))
            awaitThreadWaiting(waiter.thread)
            canceled.set(true)
            unlockHolder()

            assert(waiter.result().isEmpty)
            assert(!maRan.get())
          }
        }

        // Mutex must not be leaked after cancellation right after acquisition
        assert(canAcquireFromAnotherThread(m))

        // Reusable effect must also succeed on a fresh non-canceled run
        assertEq(effect.run(new AtomicBoolean(false)).getOrElse(-1), 42)
        assert(maRan.get())
        assert(canAcquireFromAnotherThread(m))
      }

      "doesNotStarveForkJoinPool" - {
        val threadFactory = new ForkJoinPool.ForkJoinWorkerThreadFactory {
          override def newThread(pool: ForkJoinPool): ForkJoinWorkerThread =
            new ForkJoinWorkerThread(pool) with BlockContext {
              override def blockOn[T](thunk: => T)(implicit permission: CanAwait): T = {
                var result: T = null.asInstanceOf[T]
                ForkJoinPool.managedBlock(new ForkJoinPool.ManagedBlocker {
                  private var done = false
                  override def block(): Boolean = {
                    result = thunk
                    done = true
                    true
                  }
                  override def isReleasable: Boolean = done
                })
                result
              }
            }
        }

        val pool = new ForkJoinPool(2, threadFactory, null, false)
        val ec: ExecutionContext = ExecutionContext.fromExecutorService(pool)
        implicit val em: ExecutionModel[Future] = ExecutionModel.scalaFuture(ec)
        val m = Mutex()
        val release = Promise[Int]()

        try {
          val acquired = new CountDownLatch(1)
          val f1 = m.monadic({
            acquired.countDown()
            release.future
          }, Duration.Inf, 5.millis)
          assert(acquired.await(2, TimeUnit.SECONDS))

          // Launch more waiters than pool parallelism (2); without `blocking`, all workers block
          // in `semaphore.acquire()` and starve f1's `doFinally` unlock.
          val waiters = Vector.tabulate(4)(i => m.monadic(Future(i + 2)(ec), Duration.Inf, 5.millis))
          Thread.sleep(50)
          release.trySuccess(1)

          val results = Await.result(Future.sequence(f1 +: waiters), 2.seconds)
          assertEq(results.sum, 15)
          assert(canAcquireFromAnotherThread(m))
        } finally {
          release.trySuccess(1)
          pool.shutdownNow()
          assert(pool.awaitTermination(5, TimeUnit.SECONDS))
        }
      }

      "nonFiniteNonPositiveWaitDoesNotInfiniteLoop" - {
        def check(wait: Duration): Unit = {
          val m = Mutex()
          var retries = 0
          implicit val em: ExecutionModel[Id] = customIdEm(Instant.now(), { _ =>
            retries += 1
            if (retries > 5)
              throw new java.lang.AssertionError(s"Infinite retry loop on unlocked mutex for wait=$wait")
          })
          val res = m.monadic[Id, Int](42, wait, 5.millis)
          assertEq(res, 42)
          assertEq(retries, 0)
          assert(canAcquireFromAnotherThread(m))

          val futRes = Await.result(
            m.monadic(Future.successful(43), wait, 5.millis)(ExecutionModel.scalaFuture),
            1.second
          )
          assertEq(futRes, 43)
          assert(canAcquireFromAnotherThread(m))
        }

        "minusInf" - check(Duration.MinusInf)
        "undefined" - check(Duration.Undefined)
      }
    }

  }
}

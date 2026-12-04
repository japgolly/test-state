package teststate.selenium

import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.{Semaphore, TimeUnit}
import scala.concurrent.blocking
import scala.concurrent.duration.Duration
import teststate.data._
import teststate.typeclass.ExecutionModel

final class Mutex {
  private val semaphore = new Semaphore(1)
  private var owner: AnyRef = null
  private var holds: Int = 0

  private def tryReenter(): Boolean = synchronized {
    val t = Thread.currentThread()
    if (owner eq t) {
      holds += 1
      true
    } else
      false
  }

  private def onAcquired(newOwner: AnyRef): Unit = synchronized {
    owner = newOwner
    holds = 1
  }

  private def tryAcquireSemaphore(wait: Duration): Boolean =
    if (!wait.isFinite) {
      if (wait == Duration.Inf) {
        blocking(semaphore.acquire())
        true
      } else
        false
    } else if (wait <= Duration.Zero)
      semaphore.tryAcquire()
    else
      blocking(semaphore.tryAcquire(wait.toNanos, TimeUnit.NANOSECONDS))

  def lock(): Unit = {
    if (!tryReenter()) {
      blocking(semaphore.acquire())
      onAcquired(Thread.currentThread())
    }
  }

  def tryLock(wait: Duration): Boolean =
    if (tryReenter())
      true
    else if (tryAcquireSemaphore(wait)) {
      onAcquired(Thread.currentThread())
      true
    } else
      false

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

  def unlock(): Unit =
    unlockOwner(Thread.currentThread())

  def apply[A](a: => A): A = {
    lock()
    try a finally unlock()
  }

  def monadic[M[_], A](ma: => M[A], wait: Duration, retry: Duration)
                      (implicit EM: ExecutionModel[M]): M[A] =
    if (EM eq ExecutionModel.Immediate)
      apply(ma)
    else {
      val retryStep: M[Unit Or A] = EM.pure(Left(()))
      val effectiveWait = if (wait == Duration.Inf || (wait.isFinite && wait > Duration.Zero)) wait else Duration.Zero
      val retryNanos = if (retry.isFinite && retry > Duration.Zero) retry.toNanos else 0L

      EM.tailrec[Unit, A](()) { _ =>
        val token = new AnyRef
        val acquired = new AtomicBoolean(false)
        EM.doFinally(
          EM.flatten(
            EM.point {
              if (tryLockToken(effectiveWait, token)) {
                acquired.set(true)
                EM.map[A, Unit Or A](ma)(Right(_))
              } else
                EM.flatMap(EM.now)(now => EM.schedule(retryStep, now.plusNanos(retryNanos)))
            }
          ),
          if (acquired.compareAndSet(true, false)) EM.point(unlockOwner(token)) else EM.pure(())
        )
      }
    }
}

object Mutex {
  def apply(): Mutex =
    new Mutex
}

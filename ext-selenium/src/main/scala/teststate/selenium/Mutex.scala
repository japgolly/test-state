package teststate.selenium

import java.util.concurrent.{Semaphore, TimeUnit}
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
        semaphore.acquire()
        true
      } else
        false
    } else if (wait <= Duration.Zero)
      semaphore.tryAcquire()
    else
      semaphore.tryAcquire(wait.toNanos, TimeUnit.NANOSECONDS)

  def lock(): Unit = {
    if (!tryReenter()) {
      semaphore.acquire()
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
}

object Mutex {
  def apply(): Mutex =
    new Mutex
}

package teststate.typeclass

import java.time.Instant
import java.util.{Timer, TimerTask}
import scala.annotation.tailrec
import scala.concurrent._
import teststate.data._

trait ExecutionModel[M[_]] {
  final type F[A] = M[A]
  def point[A](a: => A): F[A]
  def pure[A](a: A): F[A]
  def map[A, B](fa: F[A])(f: A => B): F[B]
  def flatMap[A, B](fa: F[A])(f: A => F[B]): F[B]
  def tailrec[A, B](a: A)(rec: A => F[A Or B]): F[B]
  def tailrecA[A](a: A)(stop: A => Boolean)(rec: A => F[A]): F[A]
  def recover[E, A](f: => F[Failure[E] Or A])(implicit attempt: ErrorHandler[E]): F[Failure[E] Or A]
  def attempt[A](f: => F[A]): F[Throwable Or A]
  def now: F[Instant]
  def schedule[A](task: => F[A], startAt: Instant): F[A]
  def doFinally[A, B](main: => F[A], last: => F[B]): F[A]

  def flatten[A](ffa: F[F[A]]): F[A] =
    flatMap(ffa)(identity)
}

object ExecutionModel {

  trait AlreadyStackSafe[M[_]] extends ExecutionModel[M] {
    def tailrec[A, B](start: A)(rec: A => F[A Or B]): F[B] = {
      def go(e: A Or B): F[B] =
        e match {
          case Left(a) => flatMap(rec(a))(go)
          case Right(b) => pure(b)
        }
      go(Left(start))
    }
    override def tailrecA[A](start: A)(stop: A => Boolean)(rec: A => F[A]): F[A] = {
      def go(a: A): F[A] =
        if (stop(a))
          pure(a)
        else
          flatMap(rec(a))(go)
      go(start)
    }
  }

  implicit val Immediate: ExecutionModel[Id] =
    new ExecutionModel[Id] {
      override def point  [A]   (a: => A)         = a
      override def pure   [A]   (a: A)            = a
      override def map    [A, B](a: A)(f: A => B) = f(a)
      override def flatMap[A, B](a: A)(f: A => B) = f(a)
      override def flatten[A]   (a: A)            = a
      override def now                            = Instant.now()

      override def doFinally[A, B](main: => A, last: => B): A =
        try main finally {last; ()}

      def tailrec[A, B](start: A)(rec: A => A Or B): F[B] = {
        @tailrec
        def go(e: A Or B): B =
          e match {
            case Left(a) => go(rec(a))
            case Right(b) => b
          }
        go(Left(start))
      }

      override def tailrecA[A](start: A)(stop: A => Boolean)(rec: A => A): A = {
        @tailrec
        def go(a: A): A =
          if (stop(a))
            a
          else
            go(rec(a))
        go(start)
      }

      override def recover[E, A](f: => Failure[E] Or A)(implicit attempt: ErrorHandler[E]): Failure[E] Or A =
        attempt.recover(f, Left(_))

      override def attempt[A](f: => A): Throwable Or A =
        try Right(f) catch { case t: Throwable => Left(t) }

      override def schedule[A](task: => A, startAt: Instant): A = {
        val waitTime = startAt.toEpochMilli - System.currentTimeMillis()
        if (waitTime > 0)
          Platform.threadSleep(waitTime)
        task
      }
    }

  private[this] lazy val futureTimer = new Timer(true)

  implicit def scalaFuture(implicit ec: ExecutionContext): ExecutionModel[Future] =
    new AlreadyStackSafe[Future] {
      import scala.util.{Failure => ScalaFailure, Success => ScalaSuccess}

      override def point  [A]   (a: => A)                = Future(a)
      override def pure   [A]   (a: A)                   = Future successful a
      override def map    [A, B](fa: F[A])(f: A => B)    = fa.map(f)
      override def flatMap[A, B](fa: F[A])(f: A => F[B]) = fa.flatMap(f)

      override def recover[E, A](f: => F[Failure[E] Or A])(implicit attempt: ErrorHandler[E]): F[Failure[E] Or A] =
        attempt.recover(
          f.recover { case t: Throwable => Left(attempt(t)) },
          Future successful Left(_))

      override def attempt[A](f: => F[A]): F[Throwable Or A] =
        f.map(Right(_)).recover { case t: Throwable => Left(t) }

      override def now =
        Future successful Instant.now()

      override def schedule[A](task: => F[A], startAt: Instant) = {
        val promise = Promise[A]()
        def runTask(): Unit =
          try ec.execute(new Runnable {
            override def run(): Unit =
              try promise.completeWith(task) catch {
                case t: Throwable =>
                  promise.tryFailure(t)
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
            case t: Throwable => promise.tryFailure(t)
          }
        }
        promise.future
      }

      override def doFinally[A, B](main: => Future[A], last: => Future[B]): Future[A] = {
        val fa = try main catch { case t: Throwable => Future.failed(t) }
        fa.transformWith { ta =>
          val fb = try last catch { case t: Throwable => Future.failed(t) }
          fb.transform {
            case ScalaSuccess(_) => ta
            case ScalaFailure(f) =>
              ta match {
                case ScalaFailure(e) if f ne e => f.addSuppressed(e)
                case _                         => ()
              }
              ScalaFailure(f)
          }
        }
      }
    }

  def toFuture(implicit ec: ExecutionContext): Id ~~> Future =
    new (Id ~~> Future) {
      override def apply[A](a: => A) = Future(a)
    }
}

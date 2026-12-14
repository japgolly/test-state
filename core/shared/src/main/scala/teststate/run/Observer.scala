package teststate.run

import java.time.Duration
import scala.jdk.DurationConverters._
import teststate.data.{Left, Or, Right}
import teststate.typeclass.{ExecutionModel, ~~>}

final case class Observer[F[_], R, O, E](observe: R => F[E Or O])(implicit F: ExecutionModel[F]) {
  @inline def apply(r: R) = observe(r)

  def trans[G[_]: ExecutionModel](f: F ~~> G): Observer[G, R, O, E] =
    new Observer(r => f(observe(r)))

  def cmapR[RR](f: RR => R): Observer[F, RR, O, E] =
    new Observer(observe compose f)

  def pmapR[RR](f: RR => E Or R): Observer[F, RR, O, E] =
    new Observer(rr => f(rr) match {
      case Right(r) => observe(r)
      case Left(ee) => F.pure(Left(ee))
    })

  def mapO[OO](f: O => OO): Observer[F, R, OO, E] =
    new Observer(r => F.map(observe(r))(_ map f))

  def mapE[EE](f: E => EE): Observer[F, R, O, EE] =
    new Observer(r => F.map(observe(r))(_ leftMap f))

  /** @since 3.4.0 */
  def tap[A](f: O => F[A]): Observer[F, R, O, E] =
    new Observer(r => F.flatMap(observe(r)) {
      case ro @ Right(o) => F.map(f(o))(_ => ro)
      case l @ Left(_)   => F.pure(l)
    })

  /** @since 3.4.0 */
  def tapAttemptTimed[A](f: (Throwable Or (E Or O), Duration) => F[A]): Observer[F, R, O, E] =
    new Observer(r => F.flatMap(F.now) { start =>
      F.flatMap(F.attempt(observe(r))) { attempt =>
        F.flatMap(F.now) { end =>
          val dur = Duration.between(start, end)
          F.flatMap(f(attempt, dur)) { _ =>
            F.point(attempt match {
              case Right(result) => result
              case Left(t)       => throw t
            })
          }
        }
      }
    })

  /** Logs the observation and its duration after it completes.
    *
    * @since 3.3.0
    */
  def logAfter: Observer[F, R, O, E] =
    logAfter()

  /** Logs the observation and its duration after it completes.
    *
    * @since 3.3.0
    */
  def logAfter(colour : Boolean        = true,
               logObs : Boolean        = false,
               println: String => Unit = System.out.println(_)): Observer[F, R, O, E] = {
    var reset  = "\u001b[0m"
    var green  = "\u001b[92m"
    var red    = "\u001b[91m"
    var yellow = "\u001b[33m"
    var grey   = "\u001b[90m"
    if (!colour) {
      reset  = ""
      green  = ""
      red    = ""
      yellow = ""
      grey   = ""
    }
    val ok = s"$green✓$reset"
    val ko = s"$red✘$reset"
    tapAttemptTimed { (attempt, dur) =>
      val success = attempt match {
        case Right(Right(_)) => true
        case _               => false
      }
      def displayObs: String =
        attempt match {
          case Right(Right(o)) => "" + o
          case Right(Left(e))  => "" + e
          case Left(t)         => t.toString.takeWhile(_ != '\n')
        }
      val icon   = if (success) ok else ko
      val durStr = ReportFormat.Default.StatsFormat.sec1(dur.toScala).replace(" ", "")
      val obs    = if (logObs && success) s" $yellow$displayObs$reset" else ""
      val err    = if (!success) s" $red$displayObs$reset" else ""
      F.point {
        println(s"$icon Observation $grey$durStr$reset$obs$err")
      }
    }
  }
}

object Observer {
  def unit[F[_], R, E](implicit F: ExecutionModel[F]): Observer[F, R, Unit, E] = {
    val f = F.pure[E Or Unit](Right(()))
    new Observer(_ => f)
  }
}

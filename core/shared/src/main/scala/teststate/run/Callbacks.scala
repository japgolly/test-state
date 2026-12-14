package teststate.run

import japgolly.microlibs.name_fn._
import java.time.Duration
import scala.jdk.DurationConverters._
import teststate.data._
import teststate.typeclass._

/** @since 3.2.0 */
final case class Callbacks[F[_], -R, -O, -S, E](aroundAction: (ROS[R, O, S], Name) => F[Option[E] => F[Unit]])
                                                  (implicit val F: ExecutionModel[F]) { self =>

  def trans[G[_]](t: F ~~> G)(implicit G: ExecutionModel[G]): Callbacks[G, R, O, S, E] =
    Callbacks((ros, n) => G.map(t(self.aroundAction(ros, n)))(g => (oe: Option[E]) => t(g(oe))))

  def mapR[R2](f: R2 => R): Callbacks[F, R2, O, S, E] =
    Callbacks((ros, n) => self.aroundAction(ros.mapR(f), n))

  def mapO[O2](f: O2 => O): Callbacks[F, R, O2, S, E] =
    Callbacks((ros, n) => self.aroundAction(ros.mapO(f), n))

  def mapS[S2](f: S2 => S): Callbacks[F, R, O, S2, E] =
    Callbacks((ros, n) => self.aroundAction(ros.mapS(f), n))

  def mapE[E2](f: E2 => E): Callbacks[F, R, O, S, E2] =
    Callbacks((ros, n) => F.map(self.aroundAction(ros, n))(g => oe => g(oe.map(f))))

  def ++[R2 <: R, O2 <: O, S2 <: S](next: Callbacks[F, R2, O2, S2, E]): Callbacks[F, R2, O2, S2, E] =
    Callbacks((r, n) =>
      F.flatMap(self.aroundAction(r, n))(f1 =>
      F.flatMap(next.aroundAction(r, n))(f2 =>
        F.pure(oe =>
          F.flatMap(f1(oe))(_ => f2(oe))))))
}

// =====================================================================================================================

object Callbacks {

  @inline final implicit class InvariantOps[F[_], R, O, S, E](private val self: Callbacks[F, R, O, S, E]) extends AnyVal {
    import self._

    def when(f: (ROS[R, O, S], Name) => Boolean): Callbacks[F, R, O, S, E] = {
      val unit = F.pure(())
      val skip = F.pure((_: Option[E]) => unit)
      Callbacks((r, n) => if (f(r, n)) aroundAction(r, n) else skip)
    }

    def unless(f: (ROS[R, O, S], Name) => Boolean): Callbacks[F, R, O, S, E] =
      when(!f(_, _))
  }

  // ===================================================================================================================

  final class Dsl[F[_], R, O, S, E](implicit F: ExecutionModel[F]) {

    object aroundActions {

      @inline def apply(aroundAction: (ROS[R, O, S], Name) => F[Option[E] => F[Unit]]): Callbacks[F, R, O, S, E] =
        Callbacks(aroundAction)

      private val noopAfter: Option[E] => F[Unit] = {
        val u = F.pure(())
        _ => u
      }

      def before(f: (ROS[R, O, S], Name) => F[Unit]): Callbacks[F, R, O, S, E] =
        apply((ros, n) => F.map(f(ros, n))(_ => noopAfter))

      def after(f: (ROS[R, O, S], Name, Option[E]) => F[Unit]): Callbacks[F, R, O, S, E] =
        apply((ros, n) => F.pure(oe => f(ros, n, oe)))

      def timed(f: (ROS[R, O, S], Name, Option[E], Duration) => F[Unit]): Callbacks[F, R, O, S, E] =
        apply((ros, n) => F.map(F.now) { start =>
          oe => F.flatMap(F.now) { end =>
            val dur = Duration.between(start, end)
            f(ros, n, oe, dur)
          }
        })

      /** Logs the action and its duration after it completes.
        *
        *  @since 3.3.0 */
      def logAfter: Callbacks[F, R, O, S, E] =
        logAfter()

      /** Logs the action and its duration after it completes.
        *
        * @since 3.3.0
        */
      def logAfter(colour  : Boolean        = true,
                   logObs  : Boolean        = false,
                   logState: Boolean        = true,
                   println : String => Unit = System.out.println(_)): Callbacks[F, R, O, S, E] = {
        var reset  = "\u001b[0m"
        var green  = "\u001b[92m"
        var red    = "\u001b[91m"
        var blue   = "\u001b[34m"
        var yellow = "\u001b[33m"
        var grey   = "\u001b[90m"
        if (!colour) {
          reset  = ""
          green  = ""
          red    = ""
          blue   = ""
          yellow = ""
          grey   = ""
        }
        val ok = s"$green✓$reset"
        val ko = s"$red✘$reset"
        timed((ros, name, oe, dur) => F.point {
          val icon   = if (oe.isEmpty) ok else ko
          val durStr = ReportFormat.Default.StatsFormat.sec1(dur.toScala).replace(" ", "")
          val state  = if (logState && () != ros.state) s" $blue${ros.state}$reset" else ""
          val obs    = if (logObs) s" $yellow${ros.obs}$reset" else ""
          val err    = oe.fold("")(e => s" $red$e$reset")
          println(s"$icon ${name.value} $grey$durStr$reset$state$obs$err")
        })
      }
    }
  }

}

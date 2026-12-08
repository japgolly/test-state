package teststate.core

import teststate.core.Around.{After, Before, When}
import teststate.core.Types._
import teststate.data.{Left, Right, Sack}

object PointOps {

  final class Ops[O, S, E](private val p: Points[O, S, E]) extends AnyVal {
    private def toAround(when: When): Arounds[O, S, E] =
      p.rmap(_ map (Around.Point(_, when)))

    def before: Arounds[O, S, E] =
      toAround(Before)

    def after: Arounds[O, S, E] =
      toAround(After)

    def beforeAndAfter: Arounds[O, S, E] = {
      def go(s: Points[O, S, E]): Arounds[O, S, E] =
        s match {
          case Sack.Value(Right(pt)) =>
            Sack.Product(Vector(
              Sack.Value(Right(Around.Point(pt, Before))),
              Sack.Value(Right(Around.Point(pt, After))),
            ))
          case Sack.Value(l @ Left(_)) => Sack.Value(l)
          case Sack.Product(ss)        => if (ss.isEmpty) Sack.empty else Sack.Product(ss map go)
          case Sack.CoProduct(n, f)    => Sack.CoProduct(n, os => go(f(os)))
        }
      go(p)
    }
  }

  trait Implicits {
    implicit def pointsToPointsOps[O, S, E](p: Points[O, S, E]): Ops[O, S, E] =
      new Ops(p)
  }
}

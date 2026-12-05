package teststate.core

import japgolly.microlibs.name_fn._
import teststate.typeclass.{Conditional, Display, PolyComposable}

trait CoreExports
  extends NameImplicits
     with CheckOps       .Implicits
     with NamedOps       .Implicits
     with Conditional    .Implicits
     with PolyComposable .Implicits
     with CoreComposition.Implicits
     with PointOps       .Implicits
     with Display        .Implicits {

  type Points    [-O, -S, E] = Types.Points    [O, S, E]
  type Arounds   [-O, -S, E] = Types.Arounds   [O, S, E]
  type Invariants[-O, -S, E] = Types.Invariants[O, S, E]

  type Actions[F[_], R, O, S, E] = Action.Actions[F, R, O, S, E]
  type LoopStep[F[_], R, O, S, E] = teststate.core.LoopStep[F, R, O, S, E]

  import Types._
  implicit def autoWidenChecksToInvariants[C[-_, _], A, E](c: CheckShapeA[C, A, E])(implicit t: ToInvariants[CheckShapeA, C]): CheckShapeA[Invariant, A, E] =
    t.toInvariants(c)

  import teststate.data._
  implicit def checksInstanceDisplay[C[- _, _], A, E](implicit sc: Display[C[A, E]]): Display[CheckShapeA[C, A, E]] = {
    val displayValues = Display[NamedError[Failure[E]] Or C[A, E]](_.fold(_.name.value, sc.apply))
    Sack sackInstanceDisplay displayValues
  }

  implicit def actionsInstanceConditional[F[_], R, O, S, E]: Conditional[Actions[F, R, O, S, E], ROS[R, O, S]] =
    Sack.conditionalE[ROS[R, O, S], Action.Outer[F, R, O, S, E], E](
      Action.actionOuterInstanceConditional[F, R, O, S, E],
      n => Sack.Value(Right(Action.Outer(n, Action.Single.skip[F, R, O, S, E], Sack.empty))))

  implicit def pointsInstanceConditional[A, E]: Conditional[CheckShapeA[Point, A, E], A] =
    Sack.conditionalE[A, Point[A, E], E](
      Point.pointInstanceConditional[A, E],
      n => Sack.Value(Right(Point[A, E](n, _ => Skipped))))

  implicit def invariantsInstanceConditional[A, E]: Conditional[CheckShapeA[Invariant, A, E], A] =
    Sack.conditionalE[A, Invariant[A, E], E](
      Invariant.invariantInstanceConditional[A, E],
      n => Sack.Value(Right(Invariant.Point(Point[A, E](n, _ => Skipped)))))

  implicit def aroundsInstanceConditional[A, E]: Conditional[CheckShapeA[Around, A, E], A] =
    Sack.conditionalE[A, Around[A, E], E](
      Around.aroundInstanceConditional[A, E],
      n => Sack.Value(Right(Around.Point(Point[A, E](n, _ => Skipped), Around.After))))
}

object CoreExports extends CoreExports

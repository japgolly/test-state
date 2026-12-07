package teststate.external

import cats.{Eq => Equal2}
import japgolly.univeq.UnivEq

object Blah1
  extends teststate.CatsSupport
     with teststate.Exports

object Blah2
  extends teststate.Exports
     with teststate.CatsSupport

object CatsSupportTest {

  case class U(i: Int)
  implicit def univEqU: UnivEq[U] = UnivEq.force

  case class E(i: Int)
  object E {
    import teststate.typeclass.Equal
    implicit def equalE: Equal[E] = Equal.by_==
  }

  object test {
    import teststate.typeclass.Equal
    def apply[A](implicit e : Equal [A], ek : Equal [List[A]],
                          e2: Equal2[A], ek2: Equal2[List[A]]) = ()
  }

  object Test1 {
    import Blah1._
    test[Int]
    test[U]
    test[E]

    val d = Dsl[Unit, Int, Int]
    val mPoints     = cats.Monoid[d.Points]
    val mArounds    = cats.Monoid[d.Arounds]
    val mInvariants = cats.Monoid[d.Invariants]
    val mActions    = cats.Monoid[d.Actions]
    val mPlan       = cats.Monoid[d.Plan]
    val mStats      = cats.Monoid[Report.Stats]
  }

  object Test2 {
    import Blah2._
    test[Int]
    test[U]
    test[E]

    val d = Dsl[Unit, Int, Int]
    val mPoints     = cats.Monoid[d.Points]
    val mArounds    = cats.Monoid[d.Arounds]
    val mInvariants = cats.Monoid[d.Invariants]
    val mActions    = cats.Monoid[d.Actions]
    val mPlan       = cats.Monoid[d.Plan]
    val mStats      = cats.Monoid[Report.Stats]
  }
}

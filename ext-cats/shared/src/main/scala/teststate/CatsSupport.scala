package teststate

import cats._
import cats.arrow.Profunctor
import teststate.Exports._
import teststate.{typeclass => T}

trait CatsSupportLowPri extends T.Equal.ImplicitsLowPri {

  implicit def catsMonoidMonoComposableSeq[A](implicit e: Empty[A], c: T.PolyComposable.Mono[T.PolyComposable.SeqOp, A]): Monoid[A] =
    new Monoid[A] {
      override def empty               = e.instance
      override def combine(x: A, y: A) = c.compose(x, y)
    }
}

trait CatsSupport extends CatsSupportLowPri {

  implicit def catsMonoidMonoComposableAnd[A](implicit e: Empty[A], c: T.PolyComposable.Mono[T.PolyComposable.AndOp, A]): Monoid[A] =
    new Monoid[A] {
      override def empty               = e.instance
      override def combine(x: A, y: A) = c.compose(x, y)
    }

  implicit lazy val catsMonoidReportStats: Monoid[Report.Stats] =
    new Monoid[Report.Stats] {
      override def empty                                     = Report.Stats.empty
      override def combine(x: Report.Stats, y: Report.Stats) = x + y
    }

  implicit def catsProfunctorFromTestState[M[_, _]](implicit p: T.Profunctor[M]): Profunctor[M] =
    new Profunctor[M] {
      override def lmap [A, B, C]   (m: M[A, B])(f: C => A)            = p.lmap(m)(f)
      override def rmap [A, B, C]   (m: M[A, B])(f: B => C)            = p.rmap(m)(f)
      override def dimap[A, B, C, D](m: M[A, B])(f: C => A)(g: B => D) = p.dimap(m)(f, g)
    }

  implicit def catsNatTransToTestState[F[_], G[_]](implicit t: F ~> G): T.~~>[F, G] =
    new T.~~>[F, G] { def apply[A](fa: => F[A]) = t(fa) }

  implicit def catsNatTransFromTestState[F[_], G[_]](implicit t: T.~~>[F, G]): F ~> G =
    new (F ~> G) { def apply[A](fa: F[A]) = t(fa) }

  implicit def catsEqualFromTestState[A](implicit e: Equal[A]): Eq[A] =
    Eq.instance(e.equal)

  implicit def catsEqualToTestState[A](implicit e: Eq[A]): Equal[A] =
    Equal(e.eqv)
}

object CatsSupport extends CatsSupport

@deprecated("Use CatsSuport", "3.2.0")
trait ExtCats extends CatsSupport

@deprecated("Use CatsSuport", "3.2.0")
object ExtCats extends ExtCats

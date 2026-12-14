package teststate.dsl

import japgolly.microlibs.name_fn._
import japgolly.univeq.UnivEq
import java.time.Duration
import teststate.core.CoreExports._
import teststate.core.Types.SackE
import teststate.core._
import teststate.data._
import teststate.run.{Callbacks, Observer}
import teststate.typeclass._

object Dsl {
  def full[F[_]: ExecutionModel, R, O, S, E] =
    new Dsl[F, R, O, S, E](identity)

  def apply[R, O, S] =
    full[Id, R, O, S, String]

  import scala.concurrent._
  def future[R, O, S](implicit ec: ExecutionContext) =
    full[Future, R, O, S, String]

  trait Types[F[_], R, O, S, E] extends Any {
    final type OS                   = teststate.data.OS[O, S]
    final type ROS                  = teststate.data.ROS[R, O, S]
    final type ActionName           = NameFn[ROS]
    final type AssertionName        = NameFn[OS]
    final type AroundName           = NameFn[BeforeAfter[OS]]
    final type Points               = CoreExports.Points[O, S, E]
    final type Arounds              = CoreExports.Arounds[O, S, E]
    final type Invariants           = CoreExports.Invariants[O, S, E]
    final type Actions              = CoreExports.Actions[F, R, O, S, E]
    final type LoopStep             = CoreExports.LoopStep[F, R, O, S, E]
    final type PlanWithInitialState = teststate.run.PlanWithInitialState[F, R, O, S, E]
    final type TestWithInitialState = teststate.run.TestWithInitialState[F, R, O, S, E]
    final type Plan                 = teststate.run.Plan[F, R, O, S, E]
    final type Test                 = teststate.run.Test[F, R, O, S, E]
    final type RunnableTest         = teststate.run.RunnableTest[F, R, O, S, E]
    final type Observer             = teststate.run.Observer[F, R, O, E]
  }

  def Types[F[_], R, O, S, E]: Types[F, R, O, S, E] =
    new Types[F, R, O, S, E]{}

  trait Loop[F[_], R, O, S, E] extends Types[F, R, O, S, E] {
    import CoreExports2._

    protected implicit def em: ExecutionModel[F]
    protected def emptyAction: Actions

    final def apply(name: ActionName)(f: ROS => LoopStep): Actions = {
      val inner = Action.Loop.lift[F, R, O, S, E](f)
      Action.liftInner(inner)(name)
    }

    /** Run actions and continue the loop. */
    final def act(actions: Actions): LoopStep =
      LoopStep.Act(actions)

    /** Break the loop. */
    final def break: LoopStep =
      LoopStep.Break(None)

    /** Report a failure. */
    final def fail(failure: E): LoopStep =
      LoopStep.Fail(failure)

    /** Sleep for a specified duration then continue the loop. */
    final def sleep(duration: Duration): LoopStep =
      LoopStep.Sleep(duration, None)

    /** Sleep for a specified number of milliseconds then continue the loop. */
    final def sleepMs(milliseconds: Long): LoopStep =
      sleep(Duration.ofMillis(milliseconds))

    /** Update the state and continue the loop. */
    final def setState(s: S): LoopStep =
      act(emptyAction.updateState(_ => s))

    /** Update the state and break the loop. */
    final def setStateAndBreak(s: S): LoopStep =
      LoopStep.Break(Some(_ => Right(s)))

    /** Update the state, sleep for a specified duration, then continue the loop. */
    final def setStateAndSleep(s: S, duration: Duration): LoopStep =
      LoopStep.Sleep(duration, Some(_ => Right(s)))

    /** Update the state, sleep for a specified number of milliseconds, then continue the loop. */
    final def setStateAndSleepMs(s: S, milliseconds: Long): LoopStep =
      setStateAndSleep(s, Duration.ofMillis(milliseconds))

    /** Update the state and continue the loop. */
    final def setStateAttempt(a: E Or S): LoopStep =
      act(emptyAction.updateStateAttempt(_ => a))

    /** Update the state and break the loop. */
    final def setStateAttemptAndBreak(a: E Or S): LoopStep =
      LoopStep.Break(Some(_ => a))

    /** Update the state, sleep for a specified duration, then continue the loop. */
    final def setStateAttemptAndSleep(a: E Or S, duration: Duration): LoopStep =
      LoopStep.Sleep(duration, Some(_ => a))

    /** Update the state, sleep for a specified number of milliseconds, then continue the loop. */
    final def setStateAttemptAndSleepMs(a: E Or S, milliseconds: Long): LoopStep =
      setStateAttemptAndSleep(a, Duration.ofMillis(milliseconds))

    /** Update the state and continue the loop. */
    final def updateState(f: S => S): LoopStep =
      act(emptyAction.updateState(f))

    /** Update the state and break the loop. */
    final def updateStateAndBreak(f: S => S): LoopStep =
      LoopStep.Break(Some(os => Right(f(os.state))))

    /** Update the state, sleep for a specified duration, then continue the loop. */
    final def updateStateAndSleep(f: S => S, duration: Duration): LoopStep =
      LoopStep.Sleep(duration, Some(os => Right(f(os.state))))

    /** Update the state, sleep for a specified number of milliseconds, then continue the loop. */
    final def updateStateAndSleepMs(f: S => S, milliseconds: Long): LoopStep =
      updateStateAndSleep(f, Duration.ofMillis(milliseconds))

    /** Update the state and continue the loop. */
    final def updateStateAttempt(f: S => E Or S): LoopStep =
      act(emptyAction.updateStateAttempt(f))

    /** Update the state and break the loop. */
    final def updateStateAttemptAndBreak(f: S => E Or S): LoopStep =
      LoopStep.Break(Some(os => f(os.state)))

    /** Update the state, sleep for a specified duration, then continue the loop. */
    final def updateStateAttemptAndSleep(f: S => E Or S, duration: Duration): LoopStep =
      LoopStep.Sleep(duration, Some(os => f(os.state)))

    /** Update the state, sleep for a specified number of milliseconds, then continue the loop. */
    final def updateStateAttemptAndSleepMs(f: S => E Or S, milliseconds: Long): LoopStep =
      updateStateAttemptAndSleep(f, Duration.ofMillis(milliseconds))

    /** Update the state and continue the loop. */
    final def updateStateBy(f: OS => S): LoopStep =
      act(emptyAction.updateStateBy(f))

    /** Update the state and break the loop. */
    final def updateStateByAndBreak(f: OS => S): LoopStep =
      LoopStep.Break(Some(os => Right(f(os))))

    /** Update the state, sleep for a specified duration, then continue the loop. */
    final def updateStateByAndSleep(f: OS => S, duration: Duration): LoopStep =
      LoopStep.Sleep(duration, Some(os => Right(f(os))))

    /** Update the state, sleep for a specified number of milliseconds, then continue the loop. */
    final def updateStateByAndSleepMs(f: OS => S, milliseconds: Long): LoopStep =
      updateStateByAndSleep(f, Duration.ofMillis(milliseconds))

    /** Update the state and continue the loop. */
    final def updateStateAttemptBy(f: OS => E Or S): LoopStep =
      act(emptyAction.updateStateAttemptBy(f))

    /** Update the state and break the loop. */
    final def updateStateAttemptByAndBreak(f: OS => E Or S): LoopStep =
      LoopStep.Break(Some(f))

    /** Update the state, sleep for a specified duration, then continue the loop. */
    final def updateStateAttemptByAndSleep(f: OS => E Or S, duration: Duration): LoopStep =
      LoopStep.Sleep(duration, Some(f))

    /** Update the state, sleep for a specified number of milliseconds, then continue the loop. */
    final def updateStateAttemptByAndSleepMs(f: OS => E Or S, milliseconds: Long): LoopStep =
      updateStateAttemptByAndSleep(f, Duration.ofMillis(milliseconds))
  }
}

final class Dsl[F[_], R, O, S, E](actionMod: Action.Single[F, R, O, S, E] => Action.Single[F, R, O, S, E])
                                 (implicit EM: ExecutionModel[F]) extends Dsl.Types[F, R, O, S, E] {

  // Allows: import dsl.Types._
  val Types = Dsl.Types[F, R, O, S, E]

  def emptyAction: Actions =
    Empty.instance

  def emptyAround: Arounds =
    Empty.instance

  def emptyInvariant: Invariants =
    Empty.instance

  def emptyPlan: Plan =
    Empty.instance

  def emptyTest(observer: Observer)(implicit a: ErrorHandler[E]): Test =
    emptyPlan.withObserver(observer)(a)

  val transformer: Transformer[F, R, O, S, E, F, R, O, S, E] =
    Transformer.id[F, R, O, S, E]

  // ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

  private def sack1[A](a: A) =
    Sack.Value(Right(a))

  private def sackE(ne: NamedError[Failure[E]]) =
    Sack.Value(Left(ne))

  private def strErrorFn(implicit ev: String =:= E): Any => E =
    _ => ""

  private def strErrorFn2(implicit ev: String =:= E): (Any, Any) => E =
    (_,_) => ""

  def point(name: AssertionName)(test: OS => Option[E]): Points =
    sack1(Point(name, Tri failedOption test(_)))

  def around[A](name: AroundName)(before: OS => A)(test: (A, OS) => Option[E]): Arounds =
    sack1(Around.Delta(Around.DeltaA(name, os => Passed(before(os)), test)))

  def test(name: AssertionName)(testFn: OS => Boolean)(implicit ev: String =:= E): Points =
    test(name, strErrorFn)(testFn)

  def test(name: AssertionName, error: OS => E)(testFn: OS => Boolean): Points =
    point(name)(os => if (testFn(os)) None else Some(error(os)))

  def testAround(name: AroundName)(testFn: (OS, OS) => Boolean)(implicit ev: String =:= E): Arounds =
    testAround(name, strErrorFn2)(testFn)

  def testAround(name: AroundName, error: (OS, OS) => E)(testFn: (OS, OS) => Boolean): Arounds =
    around(name)(identity)((before, after) => if (testFn(before, after)) None else Some(error(before, after)))

  // ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

  def chooseInvariant       (n: AssertionName)(f: OS => Invariants)     : Invariants = choose(n, f)
  def chooseInvariantAttempt(n: AssertionName)(f: OS => E Or Invariants): Invariants = chooseAttempt(n, f)

  def choosePoint       (n: AssertionName)(f: OS => Points)     : Points = choose(n, f)
  def choosePointAttempt(n: AssertionName)(f: OS => E Or Points): Points = chooseAttempt(n, f)

  def chooseAround       (n: AssertionName)(f: OS => Arounds)     : Arounds = choose(n, f)
  def chooseAroundAttempt(n: AssertionName)(f: OS => E Or Arounds): Arounds = chooseAttempt(n, f)

  def chooseAction       (n: ActionName)(f: ROS => Actions)     : Actions = choose(n, f)
  def chooseActionAttempt(n: ActionName)(f: ROS => E Or Actions): Actions = chooseAttempt(n, f)

  private def choose[A, B](name: NameFn[A], f: A => Sack[A, B]): Sack[A, B] =
    Sack.CoProduct(name, f)

  private def chooseAttempt[A, B](name: NameFn[A], f: A => E Or SackE[A, B, E]): SackE[A, B, E] =
    Sack.CoProduct(name, a => f(a).recover { e =>
      val n = try Name.now(name(Some(a)).value) catch { case _: Throwable => Name(name(None).value) }
      sackE(NamedError(n, Failure NoCause e))
    })

  // ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

  def action(actionName: ActionName) =
    new ActionB(actionName)

  final class ActionB(actionName: ActionName) {
    def apply[U](f: ROS => F[U]): Actions =
      full { i =>
        val nextS: E Or S = Right(i.state)
        val next: E Or (O => E Or S) = Right(_ => nextS)
        EM.map(f(i))(_ => next)
      }

    def attempt(f: ROS => F[Option[E]]): Actions =
      full { i =>
        val s0 = i.state
        EM.map(f(i))(oe => Or.liftLeft(oe, _ => Right(s0)))
      }

    def update(f: ROS => F[S]): Actions =
      full(i => EM.map(f(i)) { s =>
        val nextS: E Or S = Right(s)
        Right((_: O) => nextS): E Or (O => E Or S)
      })

    def updateBy(f: ROS => F[O => S]): Actions =
      full(i => EM.map(f(i))(os => Right(os.andThen(Right(_)))))

    def full(f: ROS => F[E Or (O => E Or S)]): Actions = {
      val a1 = Action.Single[F, R, O, S, E](i => Some(() => f(i)))
      val a2 = actionMod(a1)
      Action.liftInner(a2)(actionName)
    }
  }

  def fail(n: ActionName)(err: => E): Actions =
    chooseActionAttempt(n)(_ => Left(err))

  def print(f: ROS => Any): Actions =
    print("Print <?>.", f)

  def print(name: => ActionName, f: ROS => Any): Actions =
    action(name)(i => EM.point {
      println(f(i))
    })

  /** Multiple calls to this result in the earlier-specified functions running inside the later-specified ones.
    */
  def withActionMod(f: Action.Single[F, R, O , S, E] => Action.Single[F, R, O , S, E]): Dsl[F, R, O, S, E] =
    new Dsl(f compose actionMod)

  /** Execute some kind of arbitrary assertion just before action execution. */
  def withPreActionAssertion(assert: ROS => F[Unit]): Dsl[F, R, O, S, E] =
    withActionMod(_.modAction((ros, actionFn) => EM.flatMap(assert(ros))(_ => actionFn())))

  // ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

  def focus(focusName: => String) =
    new Focus(focusName)

  final class Focus(focusName: => String) {
    def value[A: Display](f: OS => A) =
      new FocusValue(focusName, f)

    def option[A](f: OS => Option[A]) =
      new FocusOption(focusName, f)

    def collection[T[x] <: IterableOnce[x], A](f: OS => T[A]) =
      new FocusColl(focusName, f)

    def obsAndState[A: Display](fo: O => A, fs: S => A) =
      new ObsAndState[A](focusName, fo, fs)

    def compare[A: Display](actual: OS => A, expect: OS => A) =
      new BiFocus[A](focusName, fa = actual, fe = expect)
  }

  // ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

  final class FocusValue[A](focusName: => String, focusFn: OS => A)(implicit displayA: Display[A]) {

    def rename(n: => String) = new FocusValue[A](n, focusFn)
    def run = focusFn

    def map[B: Display](f: A => B): FocusValue[B] =
      new FocusValue(focusName, f compose focusFn)

    private def suffix(desc: String): String => String =
      _ + " " + desc

    def test(descSuffix: String)(testFn: A => Boolean)(implicit ev: String =:= E): Points =
      test(suffix(descSuffix))(testFn)

    def test(descSuffix: String, error: A => E)(testFn: A => Boolean): Points =
      test(suffix(descSuffix), error)(testFn)

    def test(desc: String => String)(testFn: A => Boolean)(implicit ev: String =:= E): Points =
      test(desc, strErrorFn)(testFn)

    def test(desc: String => String, error: A => E)(testFn: A => Boolean): Points =
      point(Name(desc(focusName))) { os =>
        val a = focusFn(os)
        if (testFn(a)) None else Some(error(a))
      }

    def testAround(descSuffix: String)(testFn: (A, A) => Boolean)(implicit ev: String =:= E): Arounds =
      testAround(suffix(descSuffix))(testFn)

    def testAround(descSuffix: String, error: (A, A) => E)(testFn: (A, A) => Boolean): Arounds =
      testAround(suffix(descSuffix), error)(testFn)

    def testAround(desc: String => String)(testFn: (A, A) => Boolean)(implicit ev: String =:= E): Arounds =
      testAround(desc, strErrorFn2)(testFn)

    def testAround(desc: String => String, error: (A, A) => E)(testFn: (A, A) => Boolean): Arounds =
      around(Name(desc(focusName)))(focusFn)((a1, os) => {
        val a2 = focusFn(os)
        if (testFn(a1, a2)) None else Some(error(a1, a2))
      })

    def assertB(positive: Boolean): AssertOps =
      new AssertOps(positive)

    def assert: AssertOps =
      new AssertOps(true)

    @inline def assert(expect: A)(implicit e: Equal[A], f: DisplayFailure[A, E]): Points =
      assert.equal(expect)(e, f)

    final class AssertOps(positive: Boolean) {
      def not = new AssertOps(!positive)

      def equal(expect: A)(implicit e: Equal[A], f: DisplayFailure[A, E]): Points =
        point(NameUtils.equal(focusName, positive, expect))(
          i => f.expectMaybeEqual(positive, ex = expect, actual = focusFn(i)))

      def equalBy(expect: OS => A)(implicit e: Equal[A], f: DisplayFailure[A, E]): Points =
        point(NameFn(NameUtils.equalFn(focusName, positive, expect)))(
          i => f.expectMaybeEqual(positive, ex = expect(i), actual = focusFn(i)))

      def equalWhenDefined(expect: Option[A])(implicit e: Equal[A], f: DisplayFailure[A, E]): Points =
        expect match {
          case Some(a) => equal(a)
          case None    => point(NameUtils.subjectShouldVerb(focusName, positive, "be <?>"))(_ => None).skip
        }

      def equalByWhenDefined(expect: OS => Option[A])(implicit e: Equal[A], f: DisplayFailure[A, E]): Points =
        sack1(Point(
          NameFn(NameUtils.equalOptionFn(focusName, positive, expect)),
          os => expect(os) match {
            case Some(a) => Tri.failedOption(f.expectMaybeEqual(positive, ex = a, actual = focusFn(os)))
            case None    => Skipped
          }
        ))

      def beforeAndAfter(before: A, after: A)(implicit e: Equal[A], f: DisplayFailure[A, E]): Arounds =
        equal(before).before & equal(after).after

      def beforeAndAfterBy(before: OS => A, after: OS => A)(implicit e: Equal[A], f: DisplayFailure[A, E]): Arounds =
        equalBy(before).before & equalBy(after).after

      private def mkAround(name: AroundName, f: (A, A) => Option[E]) =
        around(name)(focusFn)((a, os) => f(a, focusFn(os)))

      def changeTo(expect: A => A)(implicit e: Equal[A], f: DisplayFailure[A, E]): Arounds =
        mkAround(
          NameFn(NameUtils.equalFn(focusName, positive, i => expect(focusFn(i.before)))),
          (a1, a2) => f.expectMaybeEqual(positive, ex = expect(a1), actual = a2))

      def change(implicit e: Equal[A], f: DisplayFailure[A, E]): Arounds =
        mkAround(
          NameUtils.subjectShouldVerb(focusName, positive, "change"),
          (a1, a2) =>
            if (positive)
              f.expectToChange(from = a1, actual = a2)
            else
              f.expectNoChange(from = a1, actual = a2)
        )

      def noChange(implicit e: Equal[A], f: DisplayFailure[A, E]): Arounds =
        not.change

      private def changeBy(name: Name, expect: A => A)(implicit e: Equal[A], f: DisplayFailure[A, E], s: Display[A]): Arounds =
        mkAround(
          name,
          (a1, a2) =>
            if (positive)
              f.expectChange(from = a1, expected = expect(a1), actual = a2)(s, e)
            else
              f.expectNotChange(from = a1, unexpected = expect(a1), actual = a2)(s, e)
        )

      def increaseBy(a: A)(implicit n: Numeric[A], q: Equal[A], f: DisplayFailure[A, E], s: Display[A]): Arounds =
        changeBy(
          NameUtils.subjectShouldVerb(focusName, positive, "increase by " + s(a)),
          n.plus(_, a)
        )(q, f, s)

      def decreaseBy(a: A)(implicit n: Numeric[A], q: Equal[A], f: DisplayFailure[A, E], s: Display[A]): Arounds =
        changeBy(
          NameUtils.subjectShouldVerb(focusName, positive, "decrease by " + s(a)),
          n.minus(_, a)
        )(q, f, s)

      def increment(implicit n: Numeric[A], q: Equal[A], f: DisplayFailure[A, E], s: Display[A]): Arounds =
        increaseBy(n.one)(n, q, f, s)

      def decrement(implicit n: Numeric[A], q: Equal[A], f: DisplayFailure[A, E], s: Display[A]): Arounds =
        decreaseBy(n.one)(n, q, f, s)
    }
  } // FocusValue

  // ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

  final class FocusOption[A](focusName: => String, focusFn: OS => Option[A]) {

    def rename(n: => String) = new FocusOption[A](n, focusFn)
    def run = focusFn

    def filter(f: A => Boolean): FocusOption[A] =
      mapOption(_ filter f)

    def map[B](f: A => B): FocusOption[B] =
      mapOption(_ map f)

    def mapOption[B](f: Option[A] => Option[B]): FocusOption[B] =
      new FocusOption(focusName, f compose focusFn)

    def value(implicit s: Display[Option[A]]) =
      new FocusValue[Option[A]](focusName, focusFn)

    def valueBy[B](f: Option[A] => B)(implicit s: Display[B]) =
      new FocusValue[B](focusName, f compose focusFn)

    def isEmpty: FocusValue[Boolean] =
      valueBy(_.isEmpty).rename(focusName + " is empty")

    def isDefined: FocusValue[Boolean] =
      valueBy(_.isDefined).rename(focusName + " is defined")

    def assertB(positive: Boolean): AssertOps =
      new AssertOps(positive)

    def assert: AssertOps =
      new AssertOps(true)

    @inline def assert(expect: Option[A])(implicit eq: Equal[Option[A]], f: DisplayFailure[Option[A], E], s: Display[Option[A]]): Points =
      assert.equal(expect)(eq, f, s)

    final class AssertOps(positive: Boolean) {
      def not = new AssertOps(!positive)

      import OptionAssertions._

//      private def wrapExp1[I](f: I => Boolean): I => Boolean =
//        if (positive) f else f.andThen(!_)

      def empty(implicit eq: Equal[Boolean], f: DisplayFailure[Boolean, E]): Points =
        isEmpty.assert(positive)

      def defined(implicit eq: Equal[Boolean], f: DisplayFailure[Boolean, E]): Points =
        isDefined.assert(positive)

      def equal(expect: Option[A])(implicit eq: Equal[Option[A]], f: DisplayFailure[Option[A], E], s: Display[Option[A]]): Points =
        value(s).assertB(positive).equal(expect)

      def equalBy(expect: OS => Option[A])(implicit eq: Equal[Option[A]], f: DisplayFailure[Option[A], E], s: Display[Option[A]]): Points =
        value(s).assertB(positive).equalBy(expect)

      @deprecated("Use .some", "2.5.0")
      def contains[B >: A](query: B)(implicit sa: Display[B], ea: Equal[B], ev: Contains.Failure[B] => E): Points =
        some(query)

      def some[B >: A](query: B)(implicit sa: Display[B], ea: Equal[B], ev: Contains.Failure[B] => E): Points =
        point(Contains(positive).name(focusName, sa(query)))(
          os => Contains(positive)(focusFn(os), query).map(ev))

//      def existenceOf(query: A)(expect: OS => Boolean)
//                     (implicit sa: Display[A], ea: Equal[A], ev: Contains.Failure[A] => E): Points = {
//        val e = wrapExp1(expect)
//        point(Contains.nameFn(e, focusName, sa(query)))(
//          os => Contains(e(os))(focusFn(os), query).map(ev))
//      }

      def forall(criteriaDesc: => String, criteria: A => Boolean)(implicit d: Display[A], ev: Forall.Failure[A] => E): Points = {
        val q = Forall(positive)
        point(q.name(focusName, criteriaDesc))(os =>
          q(focusFn(os))(criteria).map(ev))
      }

      def exists(criteriaDesc: => String, criteria: A => Boolean)(implicit d: Display[A], ev: Exists.Failure[A] => E): Points = {
        val q = Exists(positive)
        point(q.name(focusName, criteriaDesc))(os =>
          q(focusFn(os))(criteria).map(ev))
      }

    }
  } // FocusOption

  // ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

  final class FocusColl[C[X] <: IterableOnce[X], A](focusName: => String, focusFn: OS => C[A]) {

    def rename(n: => String) = new FocusColl[C, A](n, focusFn)
    def run = focusFn

    def map[B](f: A => B): FocusColl[Vector, B] =
      mapColl(_.iterator.map(f).toVector)

    def filter(f: A => Boolean): FocusColl[Vector, A] =
      mapColl(_.iterator.filter(f).toVector)

    def mapColl[D[X] <: IterableOnce[X], B](f: C[A] => D[B]): FocusColl[D, B] =
      new FocusColl(focusName, f compose focusFn)

    def value(implicit s: Display[C[A]]) =
      new FocusValue[C[A]](focusName, focusFn)

    def valueBy[B](f: C[A] => B)(implicit s: Display[B]) =
      new FocusValue[B](focusName, f compose focusFn)

    def size = valueBy { c =>
      val ks = c.knownSize
      if (ks >= 0) ks else c.iterator.size
    }.rename(focusName + " size")

    def assertB(positive: Boolean): AssertOps =
      new AssertOps(positive)

    def assert: AssertOps =
      new AssertOps(true)

    @inline def assert(expect: A*)(implicit eq: Equal[A], sa: Display[A], ev: CollectionAssertions.EqualIncludingOrder.Failure[A] => E): Points =
      assert.equal(expect: _*)(eq, sa, ev)

    final class AssertOps(positive: Boolean) {
      def not = new AssertOps(!positive)

      //def size = valueBy(_.size).assert(positive)

      private def wrapExp1[I](f: I => Boolean): I => Boolean =
        if (positive) f else f.andThen(!_)

      import CollectionAssertions._

      def distinct(implicit sa: Display[A], ev: Distinct.Failure[A] => E): Points = {
        val d = Distinct(positive)
        point(d.name(focusName))(
          os => d(focusFn(os)).map(ev))
      }

      def containsAll(queryNames: => String)(query: OS => Set[A])(implicit sb: Display[A], ua: UnivEq[A], ev: ContainsAll.Failure[A] => E): Points = {
        val d = ContainsAll(positive)
        point(d.name(focusName, queryNames))(
          os => d(focusFn(os), query(os)).map(ev))
      }

      def containsAny(queryNames: => String)(query: OS => Set[A])(implicit sb: Display[A], ev: ContainsAny.Failure[A] => E): Points = {
        val d = ContainsAny(positive)
        point(d.name(focusName, queryNames))(
          os => d(focusFn(os), query(os)).map(ev))
      }

      def containsNone(queryNames: => String)(query: OS => Set[A])(implicit sb: Display[A], ev: ContainsAny.Failure[A] => E): Points =
        not.containsAny(queryNames)(query)

      def containsOnly(queryNames: => String)(query: OS => Set[A])(implicit sa: Display[A], ua: UnivEq[A], ev: ContainsOnly.Failure[A] => E): Points = {
        val d = ContainsOnly(positive)
        point(d.name(focusName, queryNames))(
          os => d(focusFn(os), query(os)).map(ev))
      }

      def contains[B >: A](query: B)(implicit sa: Display[B], ea: Equal[B], ev: Contains.Failure[B] => E): Points =
        point(Contains(positive).name(focusName, sa(query)))(
          os => Contains(positive)(focusFn(os), query).map(ev))

      def existenceOf(query: A)(expect: OS => Boolean)
                     (implicit sa: Display[A], ea: Equal[A], ev: Contains.Failure[A] => E): Points = {
        val e = wrapExp1(expect)
        point(Contains.nameFn(e, focusName, sa(query)))(
          os => Contains(e(os))(focusFn(os), query).map(ev))
      }


      def existenceOfAll(allName: => String)(all: A*)(expect: OS => Boolean)
                        (implicit sa: Display[A], ua: UnivEq[A],
                         ev1: ContainsAny.FoundSome[A] => E,
                         ev2: ContainsAll.Missing[A] => E): Points =
        existenceOfAllBy(allName)(Function const UnivEq.toSet(all))(expect)

      def existenceOfAllBy(allName: => String)(all: OS => Set[A])(expect: OS => Boolean)
                          (implicit sa: Display[A], ua: UnivEq[A],
                           ev1: ContainsAny.FoundSome[A] => E,
                           ev2: ContainsAll.Missing[A] => E): Points = {
        val e = wrapExp1(expect)
        point(ExistenceOfAll.nameFn(e, focusName, allName))(
          os => ExistenceOfAll(e(os), focusFn(os), all(os)).map(_.fold(ev1, ev2)))
      }


      def equal(expect: A*)(implicit eq: Equal[A], sa: Display[A], ev: EqualIncludingOrder.Failure[A] => E): Points =
        equalBy(Function const expect)(eq, sa, ev)

      def equalBy(expect: OS => IterableOnce[A])(implicit eq: Equal[A], sa: Display[A], ev: EqualIncludingOrder.Failure[A] => E): Points = {
        val d = EqualIncludingOrder(positive)
        point(NameFn(NameUtils.equalFn(focusName, positive, expect)(sa.coll[IterableOnce])))(
          os => d(source = focusFn(os), expect = expect(os)).map(ev))
      }


      def equalIgnoringOrder(expect: A*)(implicit sa: Display[A], ev: EqualIgnoringOrder.Failure[A] => E): Points =
        equalIgnoringOrderBy(Function const expect)(sa, ev)

      def equalIgnoringOrderBy(expect: OS => IterableOnce[A])(implicit sa: Display[A], ev: EqualIgnoringOrder.Failure[A] => E): Points = {
        val d = EqualIgnoringOrder(positive)
        point(
          NameFn(NameUtils.equalFn(focusName, positive, expect)(sa.coll[IterableOnce])
            .andThen(_.map(_ + " (ignoring order)"))))(
          os => d(source = focusFn(os), expect = expect(os)).map(ev))
      }


      def elemChanges(del: A*)(add: A*)(implicit sa: Display[A], ev: ElemChanges.Failure[A] => E): Arounds =
        elemChangesBy(Function const del, Function const add)(sa, ev)

      def elemChangesBy(del: OS => IterableOnce[A], add: OS => IterableOnce[A])(implicit sa: Display[A], ev: ElemChanges.Failure[A] => E): Arounds = {
        val d = ElemChanges(positive)
        around(
          NameFn(NameUtils.collChangeFn(focusName, positive, "change", del, add)))(
          os => focusFn(os).iterator.toVector)(
          (b, os) =>
            d(ElemChanges.Args(
              before    = b,
              after     = focusFn(os),
              expectDel = del(os),
              expectAdd = add(os)
            )).map(ev))
      }

      def forall(criteriaDesc: => String, criteria: A => Boolean)(implicit d: Display[A], ev: Forall.Failure[A] => E): Points = {
        val q = Forall(positive)
        point(q.name(focusName, criteriaDesc))(os =>
          q(focusFn(os))(criteria).map(ev))
      }

      def exists(criteriaDesc: => String, criteria: A => Boolean)(implicit d: Display[A], ev: Exists.Failure[A] => E): Points = {
        val q = Exists(positive)
        point(q.name(focusName, criteriaDesc))(os =>
          q(focusFn(os))(criteria).map(ev))
      }

    }
  } // FocusColl

  // ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

  sealed class BiFocus[A](focusName: => String, fa: OS => A, fe: OS => A)(implicit displayA: Display[A]) {

    def map[B: Display](f: A => B): BiFocus[B] =
      new BiFocus(focusName, f compose fa, f compose fe)

    def assertB(positive: Boolean): AssertOps =
      new AssertOps(positive)

    def assert: AssertOps =
      new AssertOps(true)

    final class AssertOps(positive: Boolean) {
      def not = new AssertOps(!positive)

      def equal(implicit e: Equal[A], f: DisplayFailure[A, E]): Points =
        point(NameFn(NameUtils.equalFn(focusName, positive, i => fe(i))))(
          os => f.expectMaybeEqual(positive, ex = fe(os), actual = fa(os)))
    }
  }

  final class ObsAndState[A](focusName: => String, fo: O => A, fs: S => A)(implicit displayA: Display[A])
      extends BiFocus(focusName, fa = i => fo(i.obs), fe = i => fs(i.state)) {

    def obs   = new FocusValue(focusName, os => fo(os.obs))
    def state = new FocusValue(focusName, os => fs(os.state))

    override def map[B: Display](f: A => B): ObsAndState[B] =
      new ObsAndState(focusName, f compose fo, f compose fs)
  }

  // ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

  /** @since 3.2.0 */
  def callbacks: Callbacks.Dsl[F, R, O, S, E] =
      new Callbacks.Dsl

  /** @since 3.2.0 */
  object loop extends Dsl.Loop[F, R, O, S, E] {
    override protected implicit def em: ExecutionModel[F] = EM
    override protected def emptyAction: Actions = Empty.instance
  }

  /** @since 3.2.0 */
  object observer {
    def apply(f: R => F[O]): Observer =
      Observer(r => EM.map(f(r))(Right(_)))

    def attempt(f: R => F[E Or O]): Observer =
      Observer(f)

    def pure(f: R => O): Observer =
      Observer(r => EM.pure(Right(f(r))))

    def pureAttempt(f: R => E Or O): Observer =
      Observer(r => EM.pure(f(r)))

    def defer(f: => F[O]): Observer =
      deferAttempt(EM.map(f)(Right(_)))

    def deferAttempt(f: => F[E Or O]): Observer =
      Observer(_ => f)

    def watch(obs: => O)(implicit ev: Id[O] =:= F[O]): Observer =
      defer(obs)

    def watchAttempt(obs: => E Or O)(implicit ev: Id[E Or O] =:= F[E Or O]): Observer =
      deferAttempt(obs)

    def unit(implicit ev: teststate.run.Observer[F, R, Unit, E] =:= Observer): Observer =
      Observer.unit[F, R, E]
  }
}

// TODO Runner should print state & obs on failure, each assertion needn't. It should print S and/or S' depending on the type of check (pre and/or post) that failed.

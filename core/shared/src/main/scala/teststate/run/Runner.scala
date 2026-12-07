package teststate.run

import japgolly.microlibs.name_fn._
import java.time.{Duration => JavaDuration}
import scala.annotation.tailrec
import scala.collection.mutable
import teststate.core.CoreExports._
import teststate.core.Types.SackE
import teststate.core._
import teststate.data.Result.{Fail, Pass, Skip}
import teststate.data._
import teststate.typeclass._

object Runner {

  trait HalfCheck[O, S, E] {
    type A
    val check: Around.DeltaAux[OS[O, S], E, A]
    val before: Tri[Failure[E], A]
  }

  def HalfCheck[O, S, E, a](_check: Around.DeltaAux[OS[O, S], E, a])(_before: Tri[Failure[E], a]): HalfCheck[O, S, E] =
    new HalfCheck[O, S, E] {
      override type A = a
      override val check = _check
      override val before = _before
    }

  val ActionName    : Name = "Action"
  val PreName       : Name = "Pre-conditions"
  val PostName      : Name = "Post-conditions"
  val InvariantsName: Name = "Invariants"

  val Reference    = "Reference"
  val Observation  = "Observation"
  val UpdateState  = "Update expected state"
  val InitialState = "Initial state."

  private val emptyName: Name =
    Name.now("")

  private def sleepStepName(d: JavaDuration): Name = {
    val prefix = "Sleep for "
    if (d.isZero)
      Name.now(prefix + "0ms")
    else {
      val neg       = d.isNegative
      val abs       = if (neg) d.negated() else d
      val totalSecs = abs.getSeconds
      val hours     = totalSecs / 3600
      val mins      = (totalSecs % 3600) / 60
      val secs      = totalSecs % 60
      val nanos     = abs.getNano
      val ms        = nanos / 1000000
      val us        = (nanos % 1000000) / 1000
      val ns        = nanos % 1000

      val sb = new java.lang.StringBuilder(prefix)
      if (neg)
        sb.append('-')
      var sep = false
      def add(v: Long, unit: String): Unit =
        if (v != 0) {
          if (sep)
            sb.append(' ')
          sb.append(v).append(unit)
          sep = true
        }
      add(hours, "h")
      add(mins, "m")
      add(secs, "s")
      add(ms, "ms")
      add(us, "μs")
      add(ns, "ns")
      Name.now(sb.toString())
    }
  }

  val notRightRight: (Any Or (Any Or Any)) => Boolean = {
    case x: Right[_] => x.isLeft
    case _ => true
  }

  val obsAndTestFailed: (Any Or (Any, PostCheckResults[Any])) => Boolean = {
    case Right((_, hh)) => hh.retry
    case _ => true
  }

  private def foreachSackWithNameFn[I, A](sack: Sack[I, A])(i: I)(err: (NameFn[I], Throwable) => Unit)(f: A => Unit): Boolean = {
    var coproductFound = false
    def go(s: Sack[I, A]): Unit =
      s match {
        case Sack.Value(a)        => f(a)
        case Sack.Product(ss)     => ss foreach go
        case Sack.CoProduct(n, p) =>
          coproductFound = true
          ErrorHandler.id.attempt(p(i)) match {
            case Right(s) => go(s)
            case Left(e)  => err(n, e.failure)
          }
      }
    go(sack)
    coproductFound
  }

  final def foreachSack[I, A](sack: Sack[I, A])(i: I)(err: (Name, Throwable) => Unit)(f: A => Unit): Boolean =
    foreachSackWithNameFn(sack)(i)((n, t) => err(ErrorHandler.byToString.name(n, Some(i)), t))(f)

  def foreachSackE[A, B, E](s: SackE[A, B, E])(a: A)(f: NamedError[Failure[E]] Or B => Unit)(implicit r: ErrorHandler[E]): Boolean =
    foreachSackWithNameFn(s)(a)((n, t) => f(Left(NamedError(r.name(n, Some(a)), r(t)))))(f)

  private sealed trait ActionStack[+A]
  private object ActionStack {
    case object End extends ActionStack[Nothing]
    final case class Slice[+A](as: Vector[A], idx: Int, next: ActionStack[A]) extends ActionStack[A]
  }

  private case class ActionQueue[F[_], R, O, S, E](head: NamedError[Failure[E]] Or Action.Outer[F, R, O, S, E],
                                                   tail: ActionStack[Actions[F, R, O, S, E]])

  private case class Progress[F[_], R, O, S, E](queue  : Option[ActionQueue[F, R, O, S, E]],
                                                ros    : ROS[R, O, S],
                                                history: History[Failure[E]]) {
    def failure: Option[Failure[E]] = history.failure
    def failed : Boolean            = history.failed

    def :+(s: History.Step[Failure[E]])  = copy(history = history :+ s)
    def ++(s: History.Steps[Failure[E]]) = copy(history = history ++ s)
    def ++(s: History[Failure[E]])       = copy(history = history ++ s.steps)
  }

  private object Progress {
    def prepareNext[F[_], R, O, S, E](actions: Actions[F, R, O, S, E],
                                      ros    : ROS[R, O, S],
                                      history: History[Failure[E]])(implicit r: ErrorHandler[E]): Progress[F, R, O, S, E] =
      prepareNext(actions, ActionStack.End, ros, history)

    def advance[F[_], R, O, S, E](tail   : ActionStack[Actions[F, R, O, S, E]],
                                  ros    : ROS[R, O, S],
                                  history: History[Failure[E]])(implicit r: ErrorHandler[E]): Progress[F, R, O, S, E] =
      tail match {
        case ActionStack.End =>
          Progress(None, ros, history)
        case ActionStack.Slice(as, idx, next) =>
          val nextTail = if (idx + 1 < as.length) ActionStack.Slice(as, idx + 1, next) else next
          prepareNext(as(idx), nextTail, ros, history)
      }

    @tailrec
    private def prepareNext[F[_], R, O, S, E](subject: Actions[F, R, O, S, E],
                                              tail   : ActionStack[Actions[F, R, O, S, E]],
                                              ros    : ROS[R, O, S],
                                              history: History[Failure[E]])(implicit r: ErrorHandler[E]): Progress[F, R, O, S, E] =
      subject match {
        case Sack.Value(a) =>
          Progress(Some(ActionQueue(a, tail)), ros, history)

        case Sack.Product(as) =>
          as.length match {
            case 0 =>
              tail match {
                case ActionStack.End =>
                  Progress(None, ros, history)
                case ActionStack.Slice(ts, idx, next) =>
                  val nextTail = if (idx + 1 < ts.length) ActionStack.Slice(ts, idx + 1, next) else next
                  prepareNext(ts(idx), nextTail, ros, history)
              }
            case 1 =>
              prepareNext(as(0), tail, ros, history)
            case _ =>
              prepareNext(as(0), ActionStack.Slice(as, 1, tail), ros, history)
          }

        case Sack.CoProduct(n, p) =>
          def name = r.name(n, None)
          if (history.failed) {
            Progress(Some(ActionQueue(Right(Action.Outer.skip(name)), tail)), ros, history)
          } else
            r.attempt(p(ros)) match {
              case Right(as) =>
                if (as.isEmpty) {
                  val name2 = r.name(n, ros.some)
                  val history2 = history :+ History.Step(name2, Result.Pass)
                  tail match {
                    case ActionStack.End =>
                      Progress(None, ros, history2)
                    case ActionStack.Slice(ts, idx, next) =>
                      val nextTail = if (idx + 1 < ts.length) ActionStack.Slice(ts, idx + 1, next) else next
                      prepareNext(ts(idx), nextTail, ros, history2)
                  }
                } else
                  prepareNext(as, tail, ros, history)
              case Left(e) =>
                Progress(Some(ActionQueue(Left(NamedError(r.name(n, ros.some), e)), tail)), ros, history)
            }
      }
  }

  final class RefEq[+A <: AnyRef](val value: A) {
    override def hashCode = System.identityHashCode(value)
    override def equals(x: Any) = x match {
      case y: RefEq[AnyRef] => value eq y.value
      case _                => false
    }
  }

  final class UniqueListBuilder[A <: AnyRef] {
    private var first: A = null.asInstanceOf[A]
    private var set: mutable.LinkedHashSet[RefEq[A]] = null

    def isEmpty: Boolean =
      first eq null

    def +=(a: A): Unit =
      if (set ne null) {
        set.add(new RefEq(a))
        ()
      } else if (first eq null) {
        first = a
      } else if (first ne a) {
        val s = mutable.LinkedHashSet.empty[RefEq[A]]
        s.add(new RefEq(first))
        s.add(new RefEq(a))
        set = s
      }

    def iterator(): Iterator[A] =
      if (set ne null)
        set.iterator.map(_.value)
      else if (first ne null)
        Iterator.single(first)
      else
        Iterator.empty

    def result(): List[A] =
      if (set ne null)
        set.iterator.map(_.value).toList
      else if (first ne null)
        first :: Nil
      else
        Nil
  }

  case class UnpackChecks[F[_], O, S, E](befores       : F[Point        [OS[O, S], E]],
                                         deltas        : F[Around.DeltaA[OS[O, S], E]],
                                         afters        : F[Point        [OS[O, S], E]],
                                         errors        : F[NamedError[Failure[E]]],
                                         coproductFound: Boolean)

  object UnpackChecks {

    private val _empty: UnpackChecks[List, Any, Any, Any] =
      UnpackChecks[List, Any, Any, Any](Nil, Nil, Nil, Nil, false)

    def empty[O, S, E]: UnpackChecks[List, O, S, E] =
      _empty.asInstanceOf[UnpackChecks[List, O, S, E]]

    def invariants[O, S, E](invariants: Invariants[O, S, E], input: OS[O, S])
                           (implicit r: ErrorHandler[E]): UnpackChecks[List, O, S, E] =
      if (invariants.isEmpty)
        empty
      else {
        type Builder[A <: AnyRef] = UniqueListBuilder[A]
        def newBuilder[A <: AnyRef]: Builder[A] = new UniqueListBuilder[A]
        def add[A <: AnyRef](b: Builder[A], a: A): Unit = b += a
        def result[A <: AnyRef](r: Builder[A]): List[A] = r.result()

        val ds = newBuilder[Around.DeltaA[OS[O, S], E]]
        val as = newBuilder[Point        [OS[O, S], E]]
        val es = newBuilder[NamedError[Failure[E]]]

        val coproductFound =
          foreachSackE(invariants)(input) {
            case Right(Invariant.Point(p)) => add(as, p)
            case Right(Invariant.Delta(d)) => add(ds, d)
            case Left(e)                   => add(es, e)
          }

        UnpackChecks(List.empty[Point[OS[O, S], E]], result(ds), result(as), result(es), coproductFound)
      }

    def arounds[O, S, E](arounds: Arounds[O, S, E], input: OS[O, S])
                        (implicit r: ErrorHandler[E]): UnpackChecks[List, O, S, E] =
      if (arounds.isEmpty)
        empty
      else {
        import Around.{Before, After}

        type Builder[A <: AnyRef] = UniqueListBuilder[A]
        def newBuilder[A <: AnyRef]: Builder[A] = new UniqueListBuilder[A]
        def add[A <: AnyRef](b: Builder[A], a: A): Unit = b += a
        def result[A <: AnyRef](r: Builder[A]): List[A] = r.result()

        val bs = newBuilder[Point        [OS[O, S], E]]
        val ds = newBuilder[Around.DeltaA[OS[O, S], E]]
        val as = newBuilder[Point        [OS[O, S], E]]
        val es = newBuilder[NamedError[Failure[E]]]

        val coproductFound =
          foreachSackE(arounds)(input) {
            case Right(Around.Delta(d))         => add(ds, d)
            case Right(Around.Point(p, Before)) => add(bs, p)
            case Right(Around.Point(p, After))  => add(as, p)
            case Left(e)                        => add(es, e)
          }

        UnpackChecks(result(bs), result(ds), result(as), result(es), coproductFound)
      }
  }

  final case class PreCheck[+A](pre: A, invariants: A)
  final case class PostCheckResults[+A](post: History[A], invariants: History[A]) {
    def retry: Boolean =
      post.failed || invariants.failed
    def both: History[A] =
      post ++ invariants
  }
  object PostCheckResults {
    val empty = apply(History.empty, History.empty)
  }

  def run[F[_], R, O, S, E](test: Test[F, R, O, S, E])
                           (initialState: S, refFn: () => R, callbacks: Option[Callbacks[F, R, O, S, E]]): F[Report[E]] = {
    val em = test.executionModel
    em.flatten(em.point {
      val runner = new Runner[F, R, O, S, E](test.retryPolicy, callbacks)(em, test.attempt)
      runner.run(test)(initialState, refFn)
    })
  }

  @inline implicit class RunnerTriExt[E, A](private val self: Tri[E, A]) extends AnyVal {
    def noCause: Tri[Failure[E], A] =
      self.mapE(Failure NoCause _)
  }
  @inline implicit class RunnerOptionExt[E](private val self: Option[E]) extends AnyVal {
    def noCause: Option[Failure[E]] =
      self.map(Failure NoCause _)
  }

  val retryInvariants: Any Or (Any, History[Any]) => Boolean = {
    case Right((_, h)) => h.failed
    case _ => true
  }

  val retryCheckAround0: ActionResult.PreCheckFail[Any] Or Any => Boolean = {
    case Left(x) => x.retry
    case _ => false
  }

  sealed trait ActionResultF[+V, +A, +P, +FE] {
    def retry = false
  }
  object ActionResult {
    case class Success[+V, +A](s: V, a: A) extends ActionResultF[V, A, Nothing, Nothing]
    case object Skip extends ActionResultF[Nothing, Nothing, Nothing, Nothing]
    case class PreCheckFail[+P](progress: P, override val retry: Boolean) extends ActionResultF[Nothing, Nothing, P, Nothing]
    case class ActionFail[+A, +FE](failure: FE, a: A) extends ActionResultF[Nothing, A, Nothing, FE] {
      override def retry = true
    }
    case class ObsFail[+A, +FE](actionFailure: Option[FE], obsFailure: FE, a: A) extends ActionResultF[Nothing, A, Nothing, FE] {
      override def retry = true
    }
  }
}

// =====================================================================================================================

/** Internal use only. One instance per run. Don't expose. */
private final class Runner[F[_], R, O, S, E](retryPolicy: Retry.Policy, callbacks: Option[Callbacks[F, R, O, S, E]])
                                            (implicit EM: ExecutionModel[F], attempt: ErrorHandler[E]) {
  import Runner.{ActionResultF => _, _}

  private type FE   = Failure[E]
  private type H    = History[FE]
  private type HH   = PostCheckResults[FE]
  private type ROS  = teststate.data.ROS[R, O, S]
  private type Test = teststate.run.Test[F, R, O, S, E]
  private type P    = Progress[F, R, O, S, E]

  private type ActionResult[+V, +A] = Runner.ActionResultF[V, A, P, FE]

  // TODO Ref result should be in an F

  private def withRetryF[A](scope: Retry.Scope, impureRun: => F[A])(failed: A => Boolean)
                           (implicit stats: Stats.Mutable): F[A] =
    EM.flatMap(impureRun)(_withRetryF(scope, _)(impureRun, failed))

  private def withRetryF1I[A](scope: Retry.Scope, firstAttempt: => F[A])(repeatAttempts: A => F[A], failed: A => Boolean)
                            (implicit stats: Stats.Mutable): F[A] =
    EM.flatMap(firstAttempt)(_withRetryFI(scope, _)(repeatAttempts, failed))

  private def _withRetryF[A](scope: Retry.Scope, initialA: A)(retryF: => F[A], failed: A => Boolean)
                            (implicit stats: Stats.Mutable): F[A] =
    _withRetryFI(scope, initialA)(_ => retryF, failed)

  private def _withRetryFI[A](scope: Retry.Scope, initialA: A)(retryF: A => F[A], failed: A => Boolean)
                             (implicit stats: Stats.Mutable): F[A] = {
    def retryWithStats(a: A) = EM.flatMap(EM.point(stats.retries += 1))(_ => retryF(a))
    retryPolicy.retryFnI(scope, initialA)(failed, retryWithStats)
  }

  private def observeWithRetry(test: Test, ref: R): F[FE Or O] =
    withRetryF[FE Or O](Retry.Scope.Observation, observeNoRetry(test, ref))(_.isLeft)

  private def observeNoRetry(test: Test, ref: R): F[FE Or O] =
    EM.recover(EM.map(test.observer(ref))(_.leftMap(Failure NoCause _)))

  private implicit val stats: Stats.Mutable = new Stats.Mutable

  def run(test: Test)(initialState: S, refFn: () => R): F[Report[E]] = {
    stats.startTimer()

    val refNoRetry: () => F[FE Or R] =
      () => EM.point(attempt.attempt(refFn()))

    val refWithRetry: () => F[FE Or R] =
      () => withRetryF[FE Or R](Retry.Scope.Reference, refNoRetry())(_.isLeft)

    val history: F[H] =
      EM.flatMap(refWithRetry()) {
        case Right(ref) =>
          EM.flatMap(observeWithRetry(test, ref)) {
            case Right(obs) =>
              val ros = new ROS(ref, obs, initialState)
              EM.map(subtest(test, Sack.empty, refNoRetry, refWithRetry, ros, true))(_.history)

            case Left(e) =>
              val s = History.Step(Observation, Fail(e))
              val h = History(History.parent(InitialState, History(s)))
              EM pure h
          }

        case Left(e) =>
          val s = History.Step(Reference, Fail(e))
          val h = History(History.parent(InitialState, History(s)))
          EM pure h
      }

    EM.map(history) { h =>
      stats.stopTimer()
      Report(test.name, h, stats.result())
    }
  }

  /** First arg is step.failed */
  private type PostCheckFn = Boolean => ROS => HH

  private val emptyUnpackInvariants: OS[O, S] => UnpackChecks[List, O, S, E] =
    _ => UnpackChecks.empty

  private def runHalfChecks(deltas: Iterable[Around.DeltaA[OS[O, S], E]], ros: ROS): Vector[HalfCheck[O, S, E]] =
    if (deltas.isEmpty)
      Vector.empty
    else {
      val b = Vector.newBuilder[HalfCheck[O, S, E]]
      for (d0 <- deltas) {
        val d = d0.aux
        val r = attempt.attempt(d.before(ros)).fold[Tri[FE, d.A]](Failed(_), _.noCause)
        b += HalfCheck(d)(r)
        ()
      }
      b.result()
    }

  private def recordFailedHalfChecks(halfChecks: Vector[HalfCheck[O, S, E]], b: () => History.Builder[E]): Boolean = {
    var failed = false
    for (hc <- halfChecks)
      hc.before match {
        case Passed(_) | Skipped =>
          ()
        case Failed(fe) =>
          failed = true
          b() += History.Step(attempt.name(hc.check.name, None), Fail(fe))
      }
    failed
  }

  private def runPreChecks(name            : Name,
                           unpackInvariants: OS[O, S] => UnpackChecks[List, O, S, E],
                           arounds         : Arounds[O, S, E],
                           collapse        : Boolean,
                           p               : P): ActionResult.PreCheckFail[P] Or (PostCheckFn, (H, ROS, HH) => P) = {

    // Perform before
    val checksPreI = unpackInvariants(p.ros)
    val checksPreA = UnpackChecks.arounds(arounds, p.ros)
    val checksPre = PreCheck(checksPreA, checksPreI)

    var bA: History.Builder[E] = null
    if (checksPreA.errors.nonEmpty || checksPreA.befores.nonEmpty) {
      bA = History.newBuilder[E](stats)
      checksPreA.errors foreach (bA.addNE(_))
      bA.addEach(checksPreA.befores)(_.name)(p.ros.some, _.test(p.ros).noCause)
    }

    val failedA = (bA ne null) && bA.failed()
    val failedI = checksPreI.errors.nonEmpty

    if (failedA || failedI) {
      val preA = if (bA eq null) History.empty else bA.group(PreName)
      val preI =
        if (!failedI)
          History.empty
        else {
          val bI = History.newBuilder[E](stats)
          checksPreI.errors foreach (bI.addNE(_))
          bI.group(InvariantsName)
        }
      val p2 = p :+ History.parent(name, preA ++ preI)
      Left(ActionResult.PreCheckFail(p2, !failedI))

    } else {

      // Perform around-pre
      val halfChecksI: Vector[HalfCheck[O, S, E]] = runHalfChecks(checksPre.invariants.deltas, p.ros)
      val halfChecksA: Vector[HalfCheck[O, S, E]] = runHalfChecks(checksPre.pre.deltas, p.ros)

      var bI: History.Builder[E] = null
      def ensureBA(): History.Builder[E] = {
        if (bA eq null) bA = History.newBuilder[E](stats)
        bA
      }
      def ensureBI(): History.Builder[E] = {
        if (bI eq null) bI = History.newBuilder[E](stats)
        bI
      }

      val halfFailedA = recordFailedHalfChecks(halfChecksA, ensureBA)
      val halfFailedI = recordFailedHalfChecks(halfChecksI, ensureBI)

      if (halfFailedA || halfFailedI) {
        val preA = if (bA eq null) History.empty else bA.group(PreName)
        val preI = if (bI eq null) History.empty else bI.group(InvariantsName)
        val p2 = p :+ History.parent(name, preA ++ preI)
        Left(ActionResult.PreCheckFail(p2, true))

      } else {
        val pre = if (bA eq null) History.empty else bA.group(PreName)

        val postChecksFn: PostCheckFn =
          failed =>
            if (failed)
              _ => PostCheckResults.empty
            else
              ros => postChecks(halfChecksA, halfChecksI, checksPre, unpackInvariants, arounds, p, ros)

        val postAction: (H, ROS, HH) => P = {
          case (step, ros2, hh) =>
            val collapseIfNoPost = collapse && pre.isEmpty && step.steps.length == 1

            def collapsed = step.steps(0).copy(name = name)

            val result: History.Step[FE] =
              if (step.failed) {
                if (collapseIfNoPost)
                  collapsed
                else
                  History.parent(name, pre ++ step)
              } else {
                val post = hh.both
                if (collapseIfNoPost && post.isEmpty)
                  collapsed
                else
                  History.parent(name, pre ++ step ++ post)
              }
            p.copy(ros = ros2, history = p.history :+ result)
        }

        Right((postChecksFn, postAction))
      }
    }
  }

  private def runPreChecksWithRetry[A, B](preCheckFn: P => ActionResult.PreCheckFail[A] Or B,
                                          reObserve : () => F[FE Or (R, O)],
                                          p0        : P): F[ActionResult.PreCheckFail[A] Or (ROS, B)] = {
    type Res = ActionResult.PreCheckFail[A] Or (ROS, B)
    def retry(last: Res): F[Res] =
      EM.map(reObserve()) {
        case Right((r, o)) =>
          val ros = ROS(r, o, p0.ros.state)
          preCheckFn(p0.copy(ros = ros)).map((ros, _))
        case Left(_) =>
          last
      }
    withRetryF1I(Retry.Scope.PreConditions, EM.point(preCheckFn(p0).map((p0.ros, _))))(retry, retryCheckAround0)
  }

  private def postChecks(hcsA            : Vector[HalfCheck[O, S, E]],
                         hcsI            : Vector[HalfCheck[O, S, E]],
                         checksPre       : PreCheck[UnpackChecks[List, O, S, E]],
                         unpackInvariants: OS[O, S] => UnpackChecks[List, O, S, E],
                         arounds         : Arounds[O, S, E],
                         p               : P,
                         ros2            : ROS): HH = {

    // TODO This didn't work out as planned - redo unpackChecks stuff
    val checksPostA =
      if (checksPre.pre.coproductFound)
        UnpackChecks.arounds(arounds, ros2)
      else
        checksPre.pre

    val checksPostI =
      if (checksPre.invariants.coproductFound)
        unpackInvariants(ros2)
      else
        checksPre.invariants

    // Post conditions
    val post = {
      val b = History.newBuilder[E](stats)
      checksPostA.errors foreach (b.addNE(_))
      b.addEach(hcsA)(
        c => c.check.name)(Some(BeforeAfter(p.ros, ros2)),
        c => c.before.flatMap(a => Tri failedOption c.check.test(a, ros2).noCause)) // Perform around-post
      b.addEach(checksPostA.afters)(_.name)(ros2.some, _.test(ros2).noCause) // Perform post
      b.group(PostName)
    }

    // Check invariants
    val invs = {
      val b = History.newBuilder[E](stats)
      checksPostI.errors foreach (b.addNE(_))
      b.addEach(hcsI)(
        c => c.check.name)(Some(BeforeAfter(p.ros, ros2)),
        c => c.before.flatMap(a => Tri failedOption c.check.test(a, ros2).noCause))
      b.addEach(checksPostI.afters)(_.name)(ros2.some, _.test(ros2).noCause)
      b.group(InvariantsName)
    }

    PostCheckResults(post, invs)
  }

  private def runWithChecksAround(runPreChecksF: => F[ActionResult.PreCheckFail[P] Or (ROS, (PostCheckFn, (H, ROS, HH) => P))],
                                  run          : (ROS, PostCheckFn) => F[(H, ROS, HH)]): F[P] =
    EM.flatMap(runPreChecksF) {
      case Right((ros, (postCheckFn, onComplete))) =>
        EM.map(run(ros, postCheckFn))(onComplete.tupled)
      case Left(ActionResult.PreCheckFail(p2, _)) =>
        EM.pure(p2)
    }

  private def retryPostChecks(history: H, ros: ROS, postCheckFn: PostCheckFn, reObserve: () => F[FE Or (R, O)]): F[(H, ROS, HH)] = {
    val runPostChecks: ROS => (ROS, HH) = {
      val f = postCheckFn(history.failed)
      ros2 => (ros2, f(ros2))
    }

    val initialPostCheck: (ROS, HH) =
      runPostChecks(ros)

    def reObserveAndPostCheck(last: (ROS, HH)): F[(ROS, HH)] =
      EM.map(reObserve()) {
        case Right((r, o)) => runPostChecks(ROS(r, o, ros.state))
        case Left(_)       => last
      }

    val postCheckWithRetry: F[(ROS, HH)] =
      _withRetryFI(Retry.Scope.PostConditions, initialPostCheck)(reObserveAndPostCheck, _._2.retry)

    EM.map(postCheckWithRetry)(x => (history, x._1, x._2))
  }

  private def runAction[X](name      : Name,
                           actionFn  : ROS => Option[() => F[E Or (O => E Or S)]],
                           reObserve : () => F[FE Or (R, O)],
                           ros0      : ROS,
                           preChecks : ROS => ActionResult.PreCheckFail[P] Or X,
                           p0        : P): F[ActionResult[O => E Or S, (ROS, X)]] = {

    type Result = ActionResult[O => E Or S, (ROS, X)]

    def runPreChecksWithRetryFor(ros: ROS): F[ActionResult.PreCheckFail[P] Or (ROS, X)] =
      runPreChecksWithRetry(p => preChecks(p.ros), reObserve, p0.copy(ros = ros))

    def runActionOnly(ros: ROS, x: X, act: () => F[E Or (O => E Or S)]): F[Result] = {
      stats.actions += 1

      def act1(): F[FE Or (O => E Or S)] = EM.map(act())(_.leftMap(Failure NoCause _))
      def act2(): F[FE Or (O => E Or S)] = EM.recover(act1())

      def act3(): F[FE Or (O => E Or S)] =
        if (callbacks.isEmpty)
          act2()
        else
          EM.flatMap(callbacks.get.aroundAction(ros, name))(complete =>
            EM.flatMap(act2())(result =>
              EM.map(complete(result.leftOption.map(_.failure)))(_ => result)
            )
          )

      EM.map(act3()) {
        case Right(nextStateFn) => ActionResult.Success(nextStateFn, (ros, x))
        case Left(e)            => ActionResult.ActionFail(e, (ros, x))
      }
    }

    def tryAttempt(ros: ROS): F[Result] =
      attempt.attempt(actionFn(ros)) match {
        case Right(None) =>
          EM.pure(ActionResult.Skip)

        case Right(Some(act0)) =>
          EM.flatMap(runPreChecksWithRetryFor(ros)) {
            case Right((rosPass, x)) =>
              if (rosPass eq ros)
                runActionOnly(rosPass, x, act0)
              else
                attempt.attempt(actionFn(rosPass)) match {
                  case Right(Some(act)) => runActionOnly(rosPass, x, act)
                  case Right(None)      => EM.pure(ActionResult.Skip)
                  case Left(fe)         => EM.pure(ActionResult.ActionFail(fe, (rosPass, x)))
                }
            case Left(ActionResult.PreCheckFail(p2, _)) =>
              EM.pure(ActionResult.PreCheckFail(p2, false))
          }

        case Left(fe) =>
          val p2 = p0.copy(ros = ros) :+ History.Step(name, Fail(fe))
          EM.pure(ActionResult.PreCheckFail(p2, true))
      }

    def onRetry(lastFailure: Result): F[Result] =
      EM.flatMap(reObserve()) {
        case Right((r, o)) =>
          tryAttempt(ROS(r, o, ros0.state))
        case Left(e) =>
          lastFailure match {
            case ActionResult.PreCheckFail(p2, r) =>
              EM.pure(ActionResult.PreCheckFail(p2, r))
            case _ =>
              val actionFailure: Option[FE] =
                lastFailure match {
                  case ActionResult.ActionFail(fe, _) => Some(fe)
                  case ActionResult.ObsFail(fe, _, _) => fe
                  case _                              => None
                }
              val lastROS_X: (ROS, X) =
                lastFailure match {
                  case ActionResult.ActionFail(_, rx) => rx
                  case ActionResult.ObsFail(_, _, rx) => rx
                  case _                              => (ros0, null.asInstanceOf[X])
                }
              EM.pure(ActionResult.ObsFail(actionFailure, e, lastROS_X))
          }
      }

    withRetryF1I(Retry.Scope.Action, tryAttempt(ros0))(onRetry, _.retry)
  }

  private def subtest(test: Test,
                      nonInitialInvariants: Invariants[O, S, E],
                      refNoRetry: () => F[FE Or R],
                      refWithRetry: () => F[FE Or R],
                      initROS: ROS,
                      summariseFinalResult: Boolean): F[P] = {

    val invariants = nonInitialInvariants & test.invariants

    val unpackInvariants: OS[O, S] => UnpackChecks[List, O, S, E] =
      if (invariants.isEmpty)
        emptyUnpackInvariants
      else {
        var cached: UnpackChecks[List, O, S, E] = null
        os =>
          val c = cached
          if (c ne null)
            c
          else {
            val u = UnpackChecks.invariants(invariants, os)
            if (!u.coproductFound)
              cached = u
            u
          }
      }

    val reObserve: () => F[FE Or (R, O)] =
      () => EM.flatMap(refNoRetry()) {
        case Right(ref) => EM.map(observeNoRetry(test, ref))(_.map((ref, _)))
        case Left(e)    => EM.pure(Left(e))
      }

    def start(actions: Actions[F, R, O, S, E], ros: ROS, history: H = History.empty) =
      go(Progress.prepareNext(actions, ros, history))

    def go(p0: P): F[P] =
      EM.tailrecA(p0)(_.queue.isEmpty) { p =>
        val queue = p.queue.get
        import p.ros

        val processNextStep: F[P] =
          queue.head match {
            case Right(Action.Outer(nameFn, innerAction, check)) =>

              if (p.failed)
                EM.pure(p :+ History.Step.skip(nameFn))

              else {
                val name = attempt.name(nameFn, ros.some)

                innerAction match {

                  // ===================================================================================================
                  case Action.Single(prepareAction) =>

                    val actionResultF =
                      runAction(name, prepareAction, reObserve, p.ros, ros =>
                        runPreChecks(name, unpackInvariants, check, true, p.copy(ros = ros)), p)

                    def fail(f: (H, ROS, HH) => P, h: Name => H, rosFail: ROS) =
                      f(h(ActionName), rosFail, PostCheckResults.empty)

                    EM.flatMap(actionResultF) {

                      case ActionResult.Success(nextStateFn, (rosAct, (postCheckFn, onComplete))) =>
                        EM.map(observeAndTestWithRetry(refWithRetry, reObserve, test, nextStateFn, postCheckFn(false))) {
                          case Right((ros2, hh)) => onComplete(histPassFn(ActionName), ros2, hh)
                          case Left((where, fe)) => fail(onComplete, hist2Fn(Pass, History.Step(where, Fail(fe))), rosAct)
                        }

                      case ActionResult.PreCheckFail(p2, _) =>
                        EM.pure(p2)

                      case ActionResult.ActionFail(e, (rosAct, (_, onComplete))) =>
                        EM pure fail(onComplete, hist1Fn(Fail(e)), rosAct)

                      case ActionResult.ObsFail(Some(ae), oe, (rosAct, (_, onComplete))) =>
                        EM pure fail(onComplete, hist2Fn(Fail(ae), History.Step(Observation, Fail(oe))), rosAct)

                      case ActionResult.ObsFail(None, e, (rosAct, (_, onComplete))) =>
                        EM pure fail(onComplete, hist1Fn(Fail(e)), rosAct)

                      case ActionResult.Skip =>
                        EM.pure(p :+ History.Step(name, Skip))
                    }

                  // ===================================================================================================
                  case Action.Group(actions, cond, modState) =>

                    def run(ros: ROS, postCheckFn: PostCheckFn): F[(H, ROS, HH)] =
                      EM.flatMap(start(actions, ros)) { childResults =>
                        if (childResults.failed || modState.isEmpty)
                          retryPostChecks(childResults.history, childResults.ros, postCheckFn, reObserve)
                        else {
                          val mod = modState.get
                          def evalModState(r: ROS): FE Or ROS =
                            attempt.attempt(mod(r.obs, r.state)) match {
                              case Right(Right(s2)) => Right(r.withState(s2))
                              case Right(Left(e))   => Left(Failure NoCause e)
                              case Left(fe)         => Left(fe)
                            }
                          def retryModState(last: FE Or ROS): F[FE Or ROS] =
                            EM.map(reObserve()) {
                              case Right((r, o)) => evalModState(ROS(r, o, childResults.ros.state))
                              case Left(_)       => last
                            }
                          EM.flatMap(_withRetryFI(Retry.Scope.PostAction, evalModState(childResults.ros))(retryModState, _.isLeft)) {
                            case Right(ros2) =>
                              retryPostChecks(childResults.history, ros2, postCheckFn, reObserve)
                            case Left(fe) =>
                              val failHist = childResults.history :+ History.Step(UpdateState, Fail(fe))
                              EM.pure((failHist, childResults.ros, PostCheckResults.empty))
                          }
                        }
                      }

                    // Retry here doesn't make sense. This bit is pure and deterministic
                    attempt.attempt(cond.permit(p.ros)) match {
                      case Right(Right(true)) =>
                        val preChecks1 = (p: P) => runPreChecks(name, unpackInvariants, check, false, p)
                        def preChecksF = runPreChecksWithRetry(preChecks1, reObserve, p)
                        runWithChecksAround(preChecksF, run)

                      case Right(Right(false)) =>
                        EM.pure(p :+ History.Step(name, Skip))

                      case Right(Left(e)) =>
                        EM.pure(p :+ History.Step(name, Fail(Failure NoCause e)))

                      case Left(e) =>
                        EM.pure(p :+ History.Step(name, Fail(e)))
                    }

                  // ===================================================================================================
                  case Action.SubTest(action, subInvariants, cond) =>
                    // Retry here doesn't make sense. This bit is pure and deterministic
                    attempt.attempt(cond.permit(p.ros)) match {
                      case Right(Right(true)) =>
                        val runFn = (ros: ROS, postChks: PostCheckFn) => {
                          val t    = Plan(action, subInvariants).withObserver(test.observer)
                          val subP = subtest(t, invariants, refNoRetry, refWithRetry, ros, false)
                          EM.flatMap(subP)(s =>
                            retryPostChecks(s.history, s.ros, postChks, reObserve))
                        }
                        val p0         = p.copy(history = History.empty)
                        val preChecks1 = (p: P) => runPreChecks(name, emptyUnpackInvariants, check, false, p)
                        def preChecksF = runPreChecksWithRetry(preChecks1, reObserve, p0)
                        val logic      = runWithChecksAround(preChecksF, runFn)
                        EM.map(logic)(s => s.copy(history = p.history ++ s.history))

                      case Right(Right(false)) =>
                        EM.pure(p :+ History.Step(name, Skip))

                      case Right(Left(e)) =>
                        EM.pure(p :+ History.Step(name, Fail(Failure NoCause e)))

                      case Left(e) =>
                        EM.pure(p :+ History.Step(name, Fail(e)))
                    }

                  // ===================================================================================================
                  case Action.Loop(run, cond) =>

                    def runLoop(ros0: ROS, postCheckFn: PostCheckFn): F[(H, ROS, HH)] = {
                      type LoopState = (ROS, H)
                      type LoopDone  = (H, ROS)
                      type Step      = teststate.core.LoopStep[F, R, O, S, E]

                      def evalStep(ros: ROS): (ROS, FE Or Step) =
                        attempt.attempt(run(ros)) match {
                          case Right(LoopStep.Fail(e)) => (ros, Left(Failure NoCause e))
                          case Right(step)             => (ros, Right(step))
                          case Left(fe)                => (ros, Left(fe))
                        }

                      def nextStepWithRetry(curRos: ROS): F[(ROS, FE Or Step)] = {
                        def retryStep(last: (ROS, FE Or Step)): F[(ROS, FE Or Step)] =
                          EM.map(reObserve()) {
                            case Right((r, o)) => evalStep(ROS(r, o, curRos.state))
                            case Left(_)       => last
                          }
                        _withRetryFI(Retry.Scope.Action, evalStep(curRos))(retryStep, _._2.isLeft)
                      }

                      def runSleep(stepRos: ROS, accHistory: H, duration: JavaDuration, modState: Option[S => E Or S]): F[LoopState Or LoopDone] = {
                        val stateResult: FE Or S =
                          modState match {
                            case None =>
                              Right(stepRos.state)
                            case Some(f) =>
                              attempt.attempt(f(stepRos.state)) match {
                                case Right(Right(s2)) => Right(s2)
                                case Right(Left(e))   => Left(Failure NoCause e)
                                case Left(fe)         => Left(fe)
                              }
                          }

                        stateResult match {
                          case Left(fe) =>
                            EM.pure(Right((accHistory :+ History.Step(UpdateState, Fail(fe)), stepRos)))

                          case Right(nextState) =>
                            val sleepName  = sleepStepName(duration)
                            val checksPreI = unpackInvariants(stepRos)
                            var bI: History.Builder[E] = null
                            def ensureBI(): History.Builder[E] = {
                              if (bI eq null) bI = History.newBuilder[E](stats)
                              bI
                            }
                            if (checksPreI.errors.nonEmpty) {
                              val b = ensureBI()
                              checksPreI.errors foreach (b.addNE(_))
                            }
                            val halfChecksI =
                              if (bI ne null) Vector.empty
                              else runHalfChecks(checksPreI.deltas, stepRos)
                            if ((bI ne null) || recordFailedHalfChecks(halfChecksI, ensureBI)) {
                              val sleepStep = History.parent(sleepName, bI.group(InvariantsName))
                              EM.pure(Right((accHistory :+ sleepStep, stepRos)))
                            } else {

                              def checkSleepInvs(ros2: ROS): H =
                                if (invariants.isEmpty)
                                  History.empty
                                else {
                                  val checksPostI =
                                    if (checksPreI.coproductFound)
                                      unpackInvariants(ros2)
                                    else
                                      checksPreI
                                  if (checksPostI.errors.isEmpty && halfChecksI.isEmpty && checksPostI.afters.isEmpty)
                                    History.empty
                                  else {
                                    val b = History.newBuilder[E](stats)
                                    checksPostI.errors foreach (b.addNE(_))
                                    b.addEach(halfChecksI)(
                                      c => c.check.name)(Some(BeforeAfter(stepRos, ros2)),
                                      c => c.before.flatMap(a => Tri failedOption c.check.test(a, ros2).noCause))
                                    b.addEach(checksPostI.afters)(_.name)(ros2.some, _.test(ros2).noCause)
                                    b.group(InvariantsName)
                                  }
                                }

                              def observeAfterSleep: F[FE Or (R, O)] =
                                withRetryF[FE Or (R, O)](Retry.Scope.Observation, reObserve())(_.isLeft)

                              def afterWake: F[LoopState Or LoopDone] =
                                EM.flatMap(observeAfterSleep) {
                                  case Left(fe) =>
                                    val sleepStep = History.parent(sleepName, History(History.Step(Observation, Fail(fe))))
                                    EM.pure(Right((accHistory :+ sleepStep, stepRos)))

                                  case Right((r2, o2)) =>
                                    val ros2 = ROS(r2, o2, nextState)
                                    val initInvs = checkSleepInvs(ros2)

                                    def retryInvs(last: (ROS, H)): F[(ROS, H)] =
                                      EM.map(reObserve()) {
                                        case Right((r3, o3)) =>
                                          val ros3 = ROS(r3, o3, nextState)
                                          (ros3, checkSleepInvs(ros3))
                                        case Left(_) =>
                                          last
                                      }

                                    EM.map(_withRetryFI(Retry.Scope.PostConditions, (ros2, initInvs))(retryInvs, _._2.failed)) {
                                      case (finalRos, invs) =>
                                        val sleepStep =
                                          if (invs.isEmpty)
                                            History.Step(sleepName, Pass)
                                          else
                                            History.parent(sleepName, invs)
                                        val nextHistory = accHistory :+ sleepStep
                                        if (invs.failed)
                                          Right((nextHistory, finalRos))
                                        else
                                          Left((finalRos, nextHistory))
                                    }
                                }

                              EM.flatMap(EM.now)(now => EM.schedule(afterWake, now.plus(duration)))
                            }
                        }
                      }

                      val loopResult: F[LoopDone] =
                        EM.tailrec[LoopState, LoopDone]((ros0, History.empty)) {
                          case (curRos, accHistory) =>
                            EM.flatMap(nextStepWithRetry(curRos)) {
                              case (failRos, Left(fe)) =>
                                EM.pure(Right((accHistory :+ History.Step(emptyName, Fail(fe)), failRos)))

                              case (stepRos, Right(step)) =>
                                step match {
                                  case LoopStep.Act(actions) =>
                                    EM.map(start(actions, stepRos)) { childResults =>
                                      val nextHistory = accHistory ++ childResults.history
                                      if (childResults.failed)
                                        Right((nextHistory, childResults.ros))
                                      else
                                        Left((childResults.ros, nextHistory))
                                    }

                                  case LoopStep.Break(modState) =>
                                    val breakResult: FE Or ROS =
                                      modState match {
                                        case None =>
                                          Right(stepRos)
                                        case Some(f) =>
                                          attempt.attempt(f(stepRos.state)) match {
                                            case Right(Right(s2)) => Right(stepRos.withState(s2))
                                            case Right(Left(e))   => Left(Failure NoCause e)
                                            case Left(fe)         => Left(fe)
                                          }
                                      }
                                    val done: LoopDone =
                                      breakResult match {
                                        case Right(finalRos) =>
                                          (History(accHistory.steps, accHistory.result + Pass), finalRos)
                                        case Left(fe) =>
                                          (accHistory :+ History.Step(UpdateState, Fail(fe)), stepRos)
                                      }
                                    EM.pure(Right(done))

                                  case LoopStep.Sleep(duration, modState) =>
                                    runSleep(stepRos, accHistory, duration, modState)

                                  case LoopStep.Fail(e) =>
                                    // Unreachable because evalStep converts LoopStep.Fail into Left
                                    EM.pure(Right((accHistory :+ History.Step(emptyName, Fail(Failure NoCause e)), stepRos)))
                                }
                            }
                        }

                      EM.flatMap(loopResult) {
                        case (loopHistory, finalRos) =>
                          retryPostChecks(loopHistory, finalRos, postCheckFn, reObserve)
                      }
                    }

                    // Retry here doesn't make sense. This bit is pure and deterministic
                    attempt.attempt(cond.permit(p.ros)) match {
                      case Right(Right(true)) =>
                        val preChecks1 = (p: P) => runPreChecks(name, unpackInvariants, check, false, p)
                        def preChecksF = runPreChecksWithRetry(preChecks1, reObserve, p)
                        runWithChecksAround(preChecksF, runLoop)

                      case Right(Right(false)) =>
                        EM.pure(p :+ History.Step(name, Skip))

                      case Right(Left(e)) =>
                        EM.pure(p :+ History.Step(name, Fail(Failure NoCause e)))

                      case Left(e) =>
                        EM.pure(p :+ History.Step(name, Fail(e)))
                    }
                }
            }

            case Left(NamedError(n, e)) =>
              val name = attempt.name(NameFn.const(n), None)
              EM.pure(p :+ History.Step(name, if (p.failed) Skip else Fail(e)))
          }

        EM.map(processNextStep)(p => Progress.advance(queue.tail, p.ros, p.history))
      }

    def runInvariants(ros: ROS): (ROS, H) = {
      val h: H =
        if (test.invariants.isEmpty)
          History.empty
        else {
          val ps = new UniqueListBuilder[Point[OS[O, S], E]]
          val es = new UniqueListBuilder[NamedError[FE]]
          foreachSackE(test.invariants)(ros) {
            case Right(Invariant.Point(p)) => ps += p
            case Right(Invariant.Delta(_)) => ()
            case Left(e)                   => es += e
          }
          if (ps.isEmpty && es.isEmpty)
            History.empty
          else {
            val b = History.newBuilder[E](stats)
            b.addEach(ps.iterator())(_.name)(ros.some, _.test(ros).noCause)
            es.iterator().foreach(b.addNE(_))
            History(History.parent(InitialState, b.history()))
          }
        }

      (ros, h)
    }

    def runInvariantsOnRetry: F[FE Or (ROS, H)] =
      EM.flatMap(refNoRetry()) {
        case Right(r) => EM.map(observeNoRetry(test, r))(_.map(o => runInvariants(ROS(r, o, initROS.state))))
        case Left(e)  => EM.pure(Left(e))
      }

    def runAfterInvariants(ros: ROS, initialHistory: H): F[P] = {
      val fh: F[P] =
        if (initialHistory.failed)
          EM.pure(Progress[F, R, O, S, E](None, ros, initialHistory))
        else
          start(test.actions, ros, initialHistory)

      EM.map(fh) { p =>
        import p.{history => h}

        // Summarise
        val h2: H =
          if (h.isEmpty)
            History(History.Step("Nothing to do.", Skip))
          else if (summariseFinalResult)
            h.result match {
              case Pass    => h :+ History.Step("All pass.", Pass)
              case Skip    => h :+ History.Step("All skipped.", Skip)
              case Fail(_) => h
            }
          else
            h

        p.copy(history = h2)
      }
    }

    val runInvariantsWithRetry: F[FE Or (ROS, H)] =
      _withRetryF[FE Or (ROS, H)](
        Retry.Scope.InitialInvariants,
        Right(runInvariants(initROS)))(
        runInvariantsOnRetry, retryInvariants)

    EM.flatMap(runInvariantsWithRetry) {
      case Right((ros, h)) => runAfterInvariants(ros, h)
      case Left(e) =>
        val s = History.Step(Observation, Fail(e))
        val h = History(History.parent(InitialState, History(s)))
        EM.pure(Progress[F, R, O, S, E](None, initROS, h))
    }
  }

  private def hist1Fn(r: Result[FE]): Name => H =
    n => History(vector1(History.Step(n, r)))

  private val histPassFn = hist1Fn(Pass)

  private def hist2Fn(r: Result[FE], hs: History.Step[FE]): Name => H =
    n => History(vector1(History.Step(n, r)) :+ hs)

  private def observeAndTestWithRetry(refWithRetry: () => F[FE Or R],
                                      reObserve   : () => F[FE Or (R, O)],
                                      test        : Test,
                                      nextStateFn : O => E Or S,
                                      postChecks  : ROS => HH)
                                      : F[(String, FE) Or (ROS, HH)] = {

    def evalNextState(ref: R, obs: O): (String, FE) Or ROS =
      attempt.attempt(nextStateFn(obs)) match {
        case Right(Right(state)) => Right(ROS(ref, obs, state))
        case Right(Left(e))      => Left((UpdateState, Failure NoCause e))
        case Left(fe)            => Left((UpdateState, fe))
      }

    def reObserveAndEvalNextState(last: (String, FE) Or ROS): F[(String, FE) Or ROS] =
      EM.map(reObserve()) {
        case Right((ref, obs)) => evalNextState(ref, obs)
        case Left(_)           => last
      }

    def reObserveAndPostCheck(last: (ROS, HH)): F[(ROS, HH)] =
      EM.map(reObserve()) {
        case Right((ref, obs)) =>
          evalNextState(ref, obs) match {
            case Right(ros) => (ros, postChecks(ros))
            case Left(_)    => last
          }
        case Left(_) =>
          last
      }

    // Phase 1: Initial post-action reference & observation (retried under Reference, then Observation)
    EM.flatMap(refWithRetry()) {
      case Left(e) =>
        EM.pure(Left((Reference, e)))

      case Right(ref0) =>
        EM.flatMap(observeWithRetry(test, ref0)) {
          case Left(e) =>
            EM.pure(Left((Observation, e)))

          case Right(obs0) =>
            // Phase 2: State update (retried under PostAction if nextStateFn fails)
            val initState: (String, FE) Or ROS = evalNextState(ref0, obs0)
            EM.flatMap(_withRetryFI(Retry.Scope.PostAction, initState)(reObserveAndEvalNextState, _.isLeft)) {
              case Left(err) =>
                EM.pure(Left(err))

              case Right(ros0) =>
                // Phase 3: Post-conditions & invariants (retried under PostConditions)
                val initPost: (ROS, HH) = (ros0, postChecks(ros0))
                EM.map(_withRetryFI(Retry.Scope.PostConditions, initPost)(reObserveAndPostCheck, _._2.retry))(Right(_))
            }
        }
    }
  }
}

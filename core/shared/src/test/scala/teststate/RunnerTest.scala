package teststate

import teststate.Exports.{testStateAssertionSettings => _, testStateEqualByUnivEq => _, _}
import teststate.TestUtil._
import teststate.data.Failure
import utest._

object RunnerTest extends TestSuite {
  implicit def equal[A]: Equal[A] = Equal.by_==

  class RecordVar(var s: Record) {
    def +=(n: String): Unit =
      s = s.copy(actions = s.actions :+ n)
  }
  case class Record(actions: Vector[String])

  val dsl = Dsl[RecordVar, Record, Unit]

  val f = dsl.focus("Actions").value(_.obs.actions)

  def expectAt(n: Int) =
    (1 to n).map("A" + _).toVector

  def a(n: Int) = dsl.action("A" + n)(_.ref += "A" + n)
    .addCheck(f.assert.equal(expectAt(n - 1)).before)
    .addCheck(f.assert.equal(expectAt(n)).after)

//  implicit class ActionExt(private val a: dsl.Action) extends AnyVal {
//    def assertAfter(n: String*): dsl.Action =
//      a.addCheck(c assertAfter n.toVector)
//  }

  val nop = dsl.action("NOP")(_ => ())

  val test = Plan.action(
    a(1)
    >> a(2)
    >> (a(3) >> a(4)).group("A34").addCheck(f.assert.beforeAndAfter(expectAt(2), expectAt(4)))
  ).withObserver(dsl.observer(_.s)).withoutState

  val test2 = Plan.action(
    f.assert(expectAt(0)) +> (dsl.action("A1")(_.ref += "A1") >> a(2)).group("A12") +> f.assert(expectAt(2))
  ).withObserver(dsl.observer(_.s)).withoutState

  def newState = new RecordVar(Record(Vector.empty))

  def delayCrash[A, B](successfulInvocations: Int)(f: A => B): A => B = {
    var i = 0
    a => {
      i += 1
      if (i <= successfulInvocations)
        f(a)
      else
        sys error "NO MORE!"
    }
  }

  override def tests = Tests {
    "pass1" - {
      val v = newState
      assertRun(test.withRef(v).run(),
        """
          |✓ A1
          |✓ A2
          |✓ A34
          |✓ All pass.
          |Performed 4 actions, 10 checks.
        """.stripMargin, showChildren = false)
      assertEq(actual = v.s, Record(Vector("A1", "A2", "A3", "A4")))
    }

    "pass2" - {
      val v = newState
      assertRun(test2.withRef(v).run(),
        """
          |✓ A12
          |  ✓ Pre-conditions
          |    ✓ Actions should be .
          |  ✓ A1
          |  ✓ A2
          |    ✓ Pre-conditions
          |      ✓ Actions should be "A1".
          |    ✓ Action
          |    ✓ Post-conditions
          |      ✓ Actions should be "A1", "A2".
          |  ✓ Post-conditions
          |    ✓ Actions should be "A1", "A2".
          |✓ All pass.
          |Performed 2 actions, 4 checks.
        """.stripMargin, showChildren = true)
      assertEq(actual = v.s, Record(Vector("A1", "A2")))
    }

    "failureReason" - {
      "action" - {
        val e = new RuntimeException("hurr")
        val test = Plan.action(dsl.action("A")(_ => throw e)).withObserver(dsl.observer(_.s)).withoutState
        val r = test.withRef(newState).run()
        r.failureReason match {
          case Some(Failure.WithCause(_, f)) => assert(e eq f)
          case x => fail("Got: " + x)
        }
      }
      "after" - {
        val e = new RuntimeException("hurr")
        val test = Plan.action(dsl.action("A")(_ => ()) +> dsl.test("x")(_ => throw e)).withObserver(dsl.observer(_.s)).withoutState
        val r = test.withRef(newState).run()
        r.failureReason match {
          case Some(Failure.WithCause(_, f)) => assert(e eq f)
          case x => fail("Got: " + x)
        }
      }
    }


    "catch" - {

      def badPoint = dsl.point("OMG")(_ => sys error "Crash!")

      "action" - {
        val test = Plan.action(dsl.action("A")(_ => sys error "Crash!")).withObserver(dsl.observer(_.s)).withoutState
        assertRun(test.withRef(newState).run(),
          """
            |✘ A -- java.lang.RuntimeException: Crash!
            |Performed 1 action, 0 checks.
          """.stripMargin)
      }

      "before" - {
        val test = Plan(nop, badPoint.before).withObserver(dsl.observer(_.s)).withoutState
        assertRun(test.withRef(newState).run(),
          """
            |✘ Initial state.
            |  ✘ OMG -- java.lang.RuntimeException: Crash!
            |Performed 0 actions, 1 check.
          """.stripMargin)
      }

      // Point-invariants don't distinguish between before/after.
      // All point-invariants are run both before and after actions.
      "after" - {
        val test = Plan(nop, badPoint.after).withObserver(dsl.observer(_.s)).withoutState
        assertRun(test.withRef(newState).run(),
          """
            |✘ Initial state.
            |  ✘ OMG -- java.lang.RuntimeException: Crash!
            |Performed 0 actions, 1 check.
          """.stripMargin)
      }

      "around" - {
        val test = Plan(nop, dsl.focus("").value(_ => 0).testAround(_ => "what?")((_: Any, _: Any) => sys error "Crashhh!")).withObserver(dsl.observer(_.s)).withoutState
        assertRun(test.withRef(newState).run(),
          """
            |✘ NOP
            |  ✓ Action
            |  ✘ Invariants
            |    ✘ what? -- java.lang.RuntimeException: Crashhh!
            |Performed 1 action, 1 check.
          """.stripMargin)
      }

      "invariants" - {
        val test = Plan(nop, badPoint).withObserver(dsl.observer(_.s)).withoutState
        assertRun(test.withRef(newState).run(),
          """
            |✘ Initial state.
            |  ✘ OMG -- java.lang.RuntimeException: Crash!
            |Performed 0 actions, 1 check.
          """.stripMargin)
      }

      "coproduct" - {
        val test = Plan(nop, dsl.chooseInvariant("Who knows?!")(_ => sys error "NO!")).withObserver(dsl.observer(_.s)).withoutState
        assertRun(test.withRef(newState).run(),
        """
          |✘ Initial state.
          |  ✘ Who knows?! -- java.lang.RuntimeException: NO!
          |Performed 0 actions, 1 check.
        """.stripMargin)
      }

      "obs1" - {
        val test = Plan.action(nop).withObserver(dsl.observer watch (sys error "NO!")).withoutState
        assertRun(test.withRef(newState).run(),
          """
            |✘ Initial state.
            |  ✘ Observation -- java.lang.RuntimeException: NO!
            |Performed 0 actions, 0 checks.
          """.stripMargin)
      }

      "obs2" - {
        val test = Plan.action(nop).withObserver(dsl.observer(delayCrash(1)(_.s))).withoutState
        assertRun(test.withRef(newState).run(),
          """
            |✘ NOP
            |  ✓ Action
            |  ✘ Observation -- java.lang.RuntimeException: NO MORE!
            |Performed 1 action, 0 checks.
          """.stripMargin)
      }

      "refInitial" - {
        val test = Plan.action(nop).withObserver(dsl.observer(_.s)).withoutState
        assertRun(test.withLazyRef(sys error "ref boom").run(),
          """
            |✘ Initial state.
            |  ✘ Reference -- java.lang.RuntimeException: ref boom
            |Performed 0 actions, 0 checks.
          """.stripMargin)
      }

      "refMidTest" - {
        val test = Plan.action(nop).withObserver(dsl.observer(_.s)).withoutState
        val refFn = delayCrash(1)((_: Unit) => newState)
        assertRun(test.withRefByName(refFn(())).run(),
          """
            |✘ NOP
            |  ✓ Action
            |  ✘ Reference -- java.lang.RuntimeException: NO MORE!
            |Performed 1 action, 0 checks.
          """.stripMargin)
      }

      "obsAround" - {
        class Yar {
          lazy val b: Boolean = throw new RuntimeException("aaaahhhh!")
        }
        val dsl = Dsl[Unit, Yar, Unit]
        val a = dsl.action("NOP")(_ => ())
          .addCheck(dsl.focus("Blah").value(_.obs.b).assert.change)
        val test = Plan.action(a).withObserver(dsl.observer watch new Yar).withoutState

        assertRun(test.withoutRef.run(),
          """
            |✘ NOP
            |  ✘ Pre-conditions
            |    ✘ Blah should change. -- java.lang.RuntimeException: aaaahhhh!
            |Performed 0 actions, 1 check.
          """.stripMargin)
      }

      "nextState" - {
        val a = dsl.action("Merf")(_ => ()).updateStateBy(_ => sys error "BERF")
        val test = Plan.action(a).withObserver(dsl.observer(_.s)).withoutState
        assertRun(test.withRef(newState).run(),
          """
            |✘ Merf
            |  ✓ Action
            |  ✘ Update expected state -- java.lang.RuntimeException: BERF
            |Performed 1 action, 0 checks.
          """.stripMargin)
      }

      "chooseCheckNameUsesCustomErrorHandler" - {
        val eh: ErrorHandler[String] = ErrorHandler(t => s"CUSTOM(${t.getMessage})")
        val d = Dsl[Unit, Unit, Unit]
        val badName: d.AssertionName = NameFn(_ => throw new RuntimeException("name boom"))
        val inv = d.chooseInvariant(badName)(_ => throw new RuntimeException("body boom"))
        val r = Plan(d.action("A")(_ => ()), inv).withObserver(d.observer.watch(()))(eh).withoutState.withoutRef.run()
        assertRun(r,
          """
            |✘ Initial state.
            |  ✘ Name exception: CUSTOM(name boom) -- CUSTOM(body boom)
            |Performed 0 actions, 1 check.
          """.stripMargin)
      }

      "lazyThrowingNameInChooseActionAttempt" - {
        val d = Dsl[Unit, Unit, Unit]
        val badName: d.ActionName = NameFn(_ => Name(sys.error("lazy action name boom")))
        val act = d.chooseActionAttempt(badName)(_ => Left("action err"))
        val r = Plan.action(act).withoutObserver.withoutState.withoutRef.run()
        assertRun(r,
          """
            |✘ Name exception: java.lang.RuntimeException: lazy action name boom -- action err
            |Performed 0 actions, 0 checks.
          """.stripMargin)
      }

      "lazyThrowingNameInChooseInvariantAttempt" - {
        val d = Dsl[Unit, Unit, Unit]
        val badName: d.AssertionName = NameFn(_ => Name(sys.error("lazy inv name boom")))
        val inv = d.chooseInvariantAttempt(badName)(_ => Left("inv err"))
        val r = Plan(d.action("A")(_ => ()), inv).withoutObserver.withoutState.withoutRef.run()
        assertRun(r,
          """
            |✘ Initial state.
            |  ✘ Name exception: java.lang.RuntimeException: lazy inv name boom -- inv err
            |Performed 0 actions, 1 check.
          """.stripMargin)
      }
    }

    "refByName" - {
      var i = 3
      val dsl = Dsl[Int, Unit, Unit]
      val inc = dsl.action("inc")(x => i = x.ref + 1)
      val h = Plan.action(inc.times(4)).withoutObserver.withoutState.withRefByName(i).run()
      assertEq(h.failure, None)
      assertEq(i, 7)
    }

    "modS" - {
      "single" - {
        var i = 9
        val dsl = Dsl[Unit, Int, Int]
        val inc = dsl.action("inc")(_ => i = i + 1)
          .updateState(_ + 8)
          .updateStateBy(_.state - 3)
          .updateState(_ - 4)
        val h = Plan.action(inc.times(3)).withObserver(dsl.observer watch i).withInitialState(i).withoutRef.run()
        assertEq(h.failure, None)
        assertEq(i, 12)
      }

      "groupCondition" - {
        var ran1 = false
        var ran2 = false
        var stateAfter = -1
        val dsl = Dsl[Unit, Unit, Int]
        val a1 = dsl.action("A1")(_ => ran1 = true)
        val a2 = dsl.action("A2")(_ => ran2 = true)
        val a3 = dsl.action("A3")(ros => stateAfter = ros.state)
        val g = (a1 >> a2).group("G").when(_.state == 0).updateState(_ + 1)
        val h = Plan.action(g >> a3).withoutObserver.withInitialState(0).withoutRef.run()
        assertEq(h.failure, None)
        assertEq(ran1, true)
        assertEq(ran2, true)
        assertEq(stateAfter, 1)
        assertEq(h.history.result, Result.Pass)
      }

      "groupConditionShortCircuit" - {
        var ran1 = false
        var ran2 = false
        var innerCondEvaluated = false
        val dsl = Dsl[Unit, Unit, Int]
        val a1 = dsl.action("A1")(_ => ran1 = true)
        val a2 = dsl.action("A2")(_ => ran2 = true)
        val g = (a1 >> a2).group("G")
          .when(_ => {
            innerCondEvaluated = true
            true
          })
          .when(_ => false)
        val h = Plan.action(g).withoutObserver.withInitialState(0).withoutRef.run()
        assertEq(h.failure, None)
        assertEq(ran1, false)
        assertEq(ran2, false)
        assertEq(innerCondEvaluated, false)
        assertEq(h.history.result, Result.Skip)
      }

      "groupConditionOuterFirst" - {
        "pmapRGuardedByWhen" - {
          val d = Dsl[Int, Unit, Unit]
          var calls = 0
          val act = d.action("Inc")(_ => calls += 1).times(2)
            .pmapR[Option[Int]](_.toRight("missing"))
            .when(_.ref.isDefined)

          val rNone = Plan.action(act).withoutObserver.withoutState.withRef(None).run()
          assertEq(rNone.failure, None)
          assertEq(rNone.result, Result.Skip)
          assertEq(calls, 0)

          val rSome = Plan.action(act).withoutObserver.withoutState.withRef(Some(1)).run()
          assertEq(rSome.failure, None)
          assertEq(rSome.result, Result.Pass)
          assertEq(calls, 2)
        }

        "pmapRSkip" - {
          val d = Dsl[Int, Unit, Unit]
          val act = d.action("Inc")(_ => ()).times(2)
            .pmapR[Unit](_ => Left("err"))
            .skip
          val r = Plan.action(act).withoutObserver.withoutState.withoutRef.run()
          assertEq(r.failure, None)
          assertEq(r.result, Result.Skip)
        }

        "whenBoomThenSkip" - {
          val d = Dsl[Unit, Unit, Unit]
          val g = (d.action("A1")(_ => ()) >> d.action("A2")(_ => ())).group("G")
            .when(_ => sys.error("boom"))
            .skip
          val r = Plan.action(g).withoutObserver.withoutState.withoutRef.run()
          assertEq(r.failure, None)
          assertEq(r.result, Result.Skip)
        }

        "loopPmapRAndWhenSkip" - {
          val d = Dsl[Int, Unit, Unit]
          val l1 = d.loop("L1")(_ => d.loop.break)
            .pmapR[Unit](_ => Left("err"))
            .skip
          val r1 = Plan.action(l1).withoutObserver.withoutState.withoutRef.run()
          assertEq(r1.failure, None)
          assertEq(r1.result, Result.Skip)

          val d2 = Dsl[Unit, Unit, Unit]
          val l2 = d2.loop("L2")(_ => d2.loop.break)
            .when(_ => sys.error("boom"))
            .skip
          val r2 = Plan.action(l2).withoutObserver.withoutState.withoutRef.run()
          assertEq(r2.failure, None)
          assertEq(r2.result, Result.Skip)
        }
      }

      "groupPostObservation" - {
        var obs = "before"
        var ran = false
        var stateAfter = -1
        val dsl = Dsl[Unit, String, Int]
        val a1 = dsl.action("A1")(_ => {
          ran = true
          obs = "after"
        })
        val a2 = dsl.action("A2")(_ => ())
        val a3 = dsl.action("A3")(ros => stateAfter = ros.state)
        val g = (a1 >> a2).group("G").updateStateAttemptBy(os =>
          if (os.obs == "after") Right(os.state + 1)
          else Left(s"Expected post-obs 'after', got '${os.obs}'")
        )
        val h = Plan.action(g >> a3).withObserver(dsl.observer watch obs).withInitialState(0).withoutRef.run()
        assertEq(h.failure, None)
        assertEq(ran, true)
        assertEq(stateAfter, 1)
        assertEq(h.history.result, Result.Pass)
      }

      "productLastSkippedUpdatesState" - {
        var ran1 = false
        var stateAfter = -1
        val dsl = Dsl[Unit, Unit, Int]
        val a1 = dsl.action("A1")(_ => ran1 = true)
        val a2 = dsl.action("A2")(_ => ()).when(_ => false)
        val a3 = dsl.action("A3")(ros => stateAfter = ros.state)
        val prod = (a1 >> a2).updateState(_ + 1)
        val h = Plan.action(prod >> a3).withoutObserver.withInitialState(0).withoutRef.run()
        assertEq(h.failure, None)
        assertEq(ran1, true)
        assertEq(stateAfter, 1)
      }

      "groupLastSkippedUpdatesStateBeforePostChecks" - {
        var obs = 10
        var ran1 = false
        var stateAfter = -1
        val dsl = Dsl[Unit, Int, Int]
        val state = dsl.focus("state").value(_.state)
        val a1 = dsl.action("A1")(_ => { ran1 = true; obs = 20 })
        val a2 = dsl.action("A2")(_ => ()).skip
        val a3 = dsl.action("A3")(ros => stateAfter = ros.state)
        val g = (a1 >> a2).group("G").updateStateBy(os => os.state + os.obs) +> state.assert(20)
        val h = Plan.action(g >> a3).withObserver(dsl.observer watch obs).withInitialState(0).withoutRef.run()
        assertEq(h.failure, None)
        assertEq(ran1, true)
        assertEq(stateAfter, 20)
        assertEq(h.history.result, Result.Pass)
      }

      "groupAllSkippedStillUpdatesState" - {
        var stateAfter = -1
        val dsl = Dsl[Unit, Unit, Int]
        val a1 = dsl.action("A1")(_ => ()).skip
        val a2 = dsl.action("A2")(_ => ()).skip
        val a3 = dsl.action("A3")(ros => stateAfter = ros.state)
        val g = (a1 >> a2).group("G").updateState(_ + 1)
        val h = Plan.action(g >> a3).withoutObserver.withInitialState(0).withoutRef.run()
        assertEq(h.failure, None)
        assertEq(stateAfter, 1)
      }

      "groupConditionSkippedDoesNotUpdateState" - {
        var stateAfter = -1
        val dsl = Dsl[Unit, Unit, Int]
        val a1 = dsl.action("A1")(_ => ())
        val a2 = dsl.action("A2")(_ => ()).skip
        val a3 = dsl.action("A3")(ros => stateAfter = ros.state)
        val g = (a1 >> a2).group("G").when(_ => false).updateState(_ + 1)
        val h = Plan.action(g >> a3).withoutObserver.withInitialState(0).withoutRef.run()
        assertEq(h.failure, None)
        assertEq(stateAfter, 0)
      }

      "productAllSkippedStillUpdatesState" - {
        var stateAfter = -1
        val dsl = Dsl[Unit, Unit, Int]
        val a1 = dsl.action("A1")(_ => ()).skip
        val a2 = dsl.action("A2")(_ => ()).skip
        val a3 = dsl.action("A3")(ros => stateAfter = ros.state)
        val prod = (a1 >> a2).updateState(_ + 1)
        val h = Plan.action(prod >> a3).withoutObserver.withInitialState(0).withoutRef.run()
        assertEq(h.failure, None)
        assertEq(stateAfter, 1)
      }
    }

    "skip" - {
      "action" - {
        var i = 0
        val a = dsl.action("A")(_ => i += 1).skip
        val test = Plan.action(a).withObserver(dsl.observer(_.s)).withoutState
        test.withRef(newState).run()
        assertEq(i, 0)
      }

      "invariant" - {
        var i = 0
        val c = dsl.point("X")(_ => {i += 1; None}).skip
        val test = Plan(a(1), c).withObserver(dsl.observer(_.s)).withoutState
        test.withRef(newState).run()
        assertEq(i, 0)
      }

      "action" - {
        var i = 0
        val c = dsl.point("X")(_ => {i += 1; None}).skip
        val d = dsl.around("Y")(_ => {i += 1; i})((_, _) => {i += 1; None}).skip
        val test = Plan.action(a(1) addCheck c.beforeAndAfter addCheck d).withObserver(dsl.observer(_.s)).withoutState
        test.withRef(newState).run()
        assertEq(i, 0)
      }

      "fail" - {
        "skip" - {
          var errEvaluated = false
          val a = dsl.fail("Should skip") { errEvaluated = true; "boom" }.skip
          val r = Plan.action(a).withObserver(dsl.observer(_.s)).withoutState.withRef(newState).run()
          assertEq(errEvaluated, false)
          assertEq(r.result, Result.Skip)
          assertEq(r.stats.performedActions, 0)
          assertRun(r,
            """
              |- Should skip
              |- All skipped.
            """.stripMargin)
        }

        "whenFalse" - {
          var errEvaluated = false
          val a = dsl.fail("Should skip") { errEvaluated = true; "boom" }.when(_ => false)
          val r = Plan.action(a).withObserver(dsl.observer(_.s)).withoutState.withRef(newState).run()
          assertEq(errEvaluated, false)
          assertEq(r.result, Result.Skip)
          assertEq(r.stats.performedActions, 0)
          assertRun(r,
            """
              |- Should skip
              |- All skipped.
            """.stripMargin)
        }

        "unlessTrue" - {
          var errEvaluated = false
          val a = dsl.fail("Should skip") { errEvaluated = true; "boom" }.unless(_ => true)
          val r = Plan.action(a).withObserver(dsl.observer(_.s)).withoutState.withRef(newState).run()
          assertEq(errEvaluated, false)
          assertEq(r.result, Result.Skip)
          assertEq(r.stats.performedActions, 0)
          assertRun(r,
            """
              |- Should skip
              |- All skipped.
            """.stripMargin)
        }

        "whenTrue" - {
          val a = dsl.fail("Should fail")("boom").when(_ => true)
          val r = Plan.action(a).withObserver(dsl.observer(_.s)).withoutState.withRef(newState).run()
          assertEq(r.failed, true)
          assertRun(r,
            """
              |✘ Should fail -- boom
              |Performed 0 actions, 0 checks.
            """.stripMargin)
        }
      }

      "chooseActionWhenGuardsChooser" - {
        val d = Dsl[Unit, Vector[String], Unit]
        var chooserCalled = false
        var picked = Option.empty[String]
        val pick = d.chooseAction("Pick") { ros =>
          chooserCalled = true
          val h = ros.obs.head // throws NoSuchElementException if unguarded on empty obs
          d.action(s"Pick $h")(_ => picked = Some(h))
        }.when(_.obs.nonEmpty)

        "emptySkipped" - {
          val r = Plan.action(pick).withObserver(d.observer.watch(Vector.empty[String])).withoutState.withoutRef.run()
          assertEq(chooserCalled, false)
          assertEq(picked, None)
          assertEq(r.result, Result.Skip)
          assertEq(r.stats.performedActions, 0)
          assertRun(r,
            """
              |- Pick
              |- All skipped.
            """.stripMargin)
        }

        "nonEmptyRuns" - {
          val r = Plan.action(pick).withObserver(d.observer.watch(Vector("a", "b"))).withoutState.withoutRef.run()
          assertEq(chooserCalled, true)
          assertEq(picked, Some("a"))
          assertEq(r.result, Result.Pass)
          assertEq(r.stats.performedActions, 1)
          assertRun(r,
            """
              |✓ Pick a
              |✓ All pass.
              |Performed 1 action, 0 checks.
            """.stripMargin)
        }
      }

      "chooseActionEmptySkip" - {
        var chooserCalled = false
        val a = dsl.chooseAction("Empty") { _ =>
          chooserCalled = true
          dsl.emptyAction
        }.skip
        val r = Plan.action(a).withObserver(dsl.observer(_.s)).withoutState.withRef(newState).run()
        assertEq(chooserCalled, false)
        assertEq(r.result, Result.Skip)
        assertEq(r.stats.performedActions, 0)
        assertRun(r,
          """
            |- Empty
            |- All skipped.
          """.stripMargin)
      }

      "chooseChecksSkip" - {
        var calls = 0
        val inv1 = dsl.chooseInvariant("Inv") { _ => calls += 1; sys.error("inv boom") }.skip
        val inv2 = dsl.chooseInvariantAttempt("InvA") { _ => calls += 1; Left("inv err") }.when(_ => false)
        val pt1  = dsl.choosePoint("Pt") { _ => calls += 1; sys.error("pt boom") }.skip
        val pt2  = dsl.choosePointAttempt("PtA") { _ => calls += 1; Left("pt err") }.when(_ => false)
        val ar1  = dsl.chooseAround("Ar") { _ => calls += 1; sys.error("ar boom") }.skip
        val ar2  = dsl.chooseAroundAttempt("ArA") { _ => calls += 1; Left("ar err") }.when(_ => false)
        val act  = nop.addCheck(pt1.beforeAndAfter).addCheck(pt2.after).addCheck(ar1).addCheck(ar2)
        val r    = Plan(act, inv1 & inv2).withObserver(dsl.observer(_.s)).withoutState.withRef(newState).run()
        assertEq(calls, 0)
        assertEq(r.failed, false)
        assertEq(r.result, Result.Pass)
        assertEq(r.stats.performedActions, 1)
        assertEq(r.stats.performedChecks, 0)
      }

      "chooseActionWhenEvaluatedOnce" - {
        val d = Dsl[Unit, Int, Unit]
        var state = 0
        var condCalls = 0
        var ranA1 = false
        var ranA2 = false
        val a1 = d.action("A1")(_ => { ranA1 = true; state = 1 })
        val a2 = d.action("A2")(_ => { ranA2 = true })
        val pick = d.chooseAction("Pick")(_ => a1 >> a2).when { ros =>
          condCalls += 1
          ros.obs == 0
        }
        val r = Plan.action(pick).withObserver(d.observer.watch(state)).withoutState.withoutRef.run()
        assertEq(condCalls, 1)
        assertEq(ranA1, true)
        assertEq(ranA2, true)
        assertEq(r.result, Result.Pass)
        assertEq(r.stats.performedActions, 2)
      }

      "subTest" - {
        "skipSkipsChecksAndInvariants" - {
          var preRan  = false
          var invRan  = false
          var actRan  = false
          var postRan = false
          val pre  = dsl.test("Pre")  { _ => preRan  = true; false }
          val inv  = dsl.test("Inv")  { _ => invRan  = true; false }
          val act  = dsl.action("A")  { _ => actRan  = true }
          val post = dsl.test("Post") { _ => postRan = true; false }
          val sub  = (pre +> Plan(act, inv).asAction("Sub") +> post).skip
          val r    = Plan.action(sub).withObserver(dsl.observer(_.s)).withoutState.withRef(newState).run()
          assertEq(preRan, false)
          assertEq(invRan, false)
          assertEq(actRan, false)
          assertEq(postRan, false)
          assertEq(r.result, Result.Skip)
          assertEq(r.stats.performedActions, 0)
          assertEq(r.stats.performedChecks, 0)
          assertRun(r,
            """
              |- Sub
              |- All skipped.
            """.stripMargin)
        }

        "whenFalseWithPassingChecksReportsSkip" - {
          val pre  = dsl.test("Pre")(_ => true)
          val inv  = dsl.test("Inv")(_ => true)
          val post = dsl.test("Post")(_ => true)
          val sub  = (pre +> Plan(nop, inv).asAction("Sub") +> post).when(_ => false)
          val r    = Plan.action(sub).withObserver(dsl.observer(_.s)).withoutState.withRef(newState).run()
          assertEq(r.result, Result.Skip)
          assertEq(r.stats.performedActions, 0)
          assertEq(r.stats.performedChecks, 0)
          assertRun(r,
            """
              |- Sub
              |- All skipped.
            """.stripMargin)
        }

        "whenEvaluatedOnceBeforeSubTest" - {
          val d = Dsl[Unit, Unit, Int]
          var condCalls = 0
          var ran1 = false
          var ran2 = false
          val a1 = d.action("A1")(_ => ran1 = true).updateState(_ + 1)
          val a2 = d.action("A2")(_ => ran2 = true)
          val sub = Plan.action(a1 >> a2).asAction("Sub").when { ros =>
            condCalls += 1
            ros.state == 0
          }
          val r = Plan.action(sub).withoutObserver.withInitialState(0).withoutRef.run()
          assertEq(condCalls, 1)
          assertEq(ran1, true)
          assertEq(ran2, true)
          assertEq(r.result, Result.Pass)
          assertEq(r.stats.performedActions, 2)
        }
      }
    }

    "choice" - {
      "invariant" - {
        var v = true
        val dsl = Dsl[Unit, Boolean, Boolean]
        val a = dsl.action("A")(_ => v = !v).updateState(!_)
        val i00 = dsl.test("IFF")(_ => true)
        val i11 = dsl.test("ITT")(_ => true)
        val i01 = dsl.test("IFT")(_ => false)
        val i10 = dsl.test("ITF")(_ => false)
        val i = dsl.chooseInvariant("I")(x => (x.obs, x.state) match {
          case (true,  true ) => i11
          case (false, false) => i00
          case (true , false) => i10
          case (false, true ) => i01
        })
        val t = Plan(a >> a, i).withObserver(dsl.observer watch v)

        v = true
        assertRun(t.withInitialState(v).withoutRef.run(),
          """
            |✓ Initial state.
            |  ✓ ITT
            |✓ A
            |  ✓ Action
            |  ✓ Invariants
            |    ✓ IFF
            |✓ A
            |  ✓ Action
            |  ✓ Invariants
            |    ✓ ITT
            |✓ All pass.
            |Performed 2 actions, 3 checks.
          """.stripMargin)

        v = false
        assertRun(t.withInitialState(v).withoutRef.run(),
          """
            |✓ Initial state.
            |  ✓ IFF
            |✓ A
            |  ✓ Action
            |  ✓ Invariants
            |    ✓ ITT
            |✓ A
            |  ✓ Action
            |  ✓ Invariants
            |    ✓ IFF
            |✓ All pass.
            |Performed 2 actions, 3 checks.
          """.stripMargin)
      }

      "invariantPreCheckErrorLabelledAsInvariants" - {
        "withPreConditions" - {
          val d = Dsl[Unit, Unit, Unit]
          var calls = 0
          val inv = d.chooseInvariantAttempt("ChooseInv") { _ =>
            calls += 1
            if (calls == 1) Right(d.emptyInvariant) else Left("bad inv")
          }
          val pre = d.test("Pre")(_ => true)
          val act = pre +> d.action("A1")(_ => ())
          val r = Plan(act, inv).withoutObserver.withoutState.withoutRef.run()
          assertRun(r,
            """
              |✘ A1
              |  ✓ Pre-conditions
              |    ✓ Pre
              |  ✘ Invariants
              |    ✘ ChooseInv -- bad inv
              |Performed 0 actions, 2 checks.
            """.stripMargin)
        }

        "withoutPreConditions" - {
          val d = Dsl[Unit, Unit, Unit]
          var calls = 0
          val inv = d.chooseInvariantAttempt("ChooseInv") { _ =>
            calls += 1
            if (calls == 1) Right(d.emptyInvariant) else Left("bad inv")
          }
          val act = d.action("A1")(_ => ())
          val r = Plan(act, inv).withoutObserver.withoutState.withoutRef.run()
          assertRun(r,
            """
              |✘ A1
              |  ✘ Invariants
              |    ✘ ChooseInv -- bad inv
              |Performed 0 actions, 1 check.
            """.stripMargin)
        }
      }

      "actionAddCheck" - {
        "multiAction" - {
          val d = Dsl[Unit, Int, Unit]
          var x = 0
          var preCalls = 0
          var postCalls = 0
          val a1 = d.action("A1")(_ => x += 1)
          val a2 = d.action("A2")(_ => x += 1)
          val pre = d.test("Pre") { os => preCalls += 1; os.obs == 0 }
          val post = d.test("Post") { os => postCalls += 1; os.obs == 2 }
          val delta = d.focus("x").value(_.obs).assert.increaseBy(2)
          val chosen = pre +> d.chooseAction("Do both")(_ => a1 >> a2) +> post +> delta
          val r = Plan.action(chosen).withObserver(d.observer.watch(x)).withoutState.withoutRef.run()
          assertEq(r.result, Result.Pass)
          assertEq(preCalls, 1)
          assertEq(postCalls, 1)
          assertEq(r.stats.performedActions, 2)
          assertEq(r.stats.performedChecks, 3)
        }

        "emptyChoice" - {
          var checkCalls = 0
          val check = dsl.test("Check") { _ => checkCalls += 1; false }
          val chosen = dsl.chooseAction("Maybe")(_ => dsl.emptyAction) +> check
          val r = Plan.action(chosen).withObserver(dsl.observer(_.s)).withoutState.withRef(newState).run()
          assertEq(checkCalls, 1)
          assertEq(r.failed, true)
          assertEq(r.stats.performedChecks, 1)
        }

        "nestedChoice" - {
          val d = Dsl[Unit, Int, Unit]
          var x = 0
          val a1 = d.action("A1")(_ => x += 1)
          val a2 = d.action("A2")(_ => x += 1)
          val nested = d.chooseAction("Outer")(_ => d.chooseAction("Inner")(_ => a1 >> a2)) +> d.focus("x").value(_.obs).assert.increaseBy(2)
          val r = Plan.action(nested).withObserver(d.observer.watch(x)).withoutState.withoutRef.run()
          assertEq(r.result, Result.Pass)
          assertEq(r.stats.performedActions, 2)
          assertEq(r.stats.performedChecks, 1)
        }
      }

      "pointBeforeAndAfter" - {
        "evaluatedOncePerPhase" - {
          val d = Dsl[Unit, Int, Unit]
          var x = 0
          var evals = 0
          var checkedObs = Vector.empty[Int]
          val pt = d.choosePoint("Choose") { os =>
            evals += 1
            d.test(s"obs=${os.obs}") { os2 => checkedObs :+= os2.obs; true }
          }
          val act = d.action("Act")(_ => x = 1) +> pt.beforeAndAfter
          val r = Plan.action(act).withObserver(d.observer.watch(x)).withoutState.withoutRef.run()
          assertEq(r.result, Result.Pass)
          assertEq(evals, 2)
          assertEq(checkedObs, Vector(0, 1))
          assertEq(r.stats.performedChecks, 2)
        }

        "attemptErrorReportedOnce" - {
          val d = Dsl[Unit, Unit, Unit]
          val pt = d.choosePointAttempt("Choose")(_ => Left("bad choice"))
          val act = d.action("Act")(_ => ()) +> pt.beforeAndAfter
          val r = Plan.action(act).withoutObserver.withoutState.withoutRef.run()
          assertEq(r.failed, true)
          assertEq(r.stats.performedChecks, 1)
          assertRun(r,
            """
              |✘ Act
              |  ✘ Pre-conditions
              |    ✘ Choose -- bad choice
              |Performed 0 actions, 1 check.
            """.stripMargin)
        }

        "exceptionReportedOnce" - {
          val d = Dsl[Unit, Unit, Unit]
          val pt = d.choosePoint("Choose")(_ => sys.error("boom"))
          val act = d.action("Act")(_ => ()) +> pt.beforeAndAfter
          val r = Plan.action(act).withoutObserver.withoutState.withoutRef.run()
          assertEq(r.failed, true)
          assertEq(r.stats.performedChecks, 1)
          assertRun(r,
            """
              |✘ Act
              |  ✘ Pre-conditions
              |    ✘ Choose -- java.lang.RuntimeException: boom
              |Performed 0 actions, 1 check.
            """.stripMargin)
        }
      }
    }

    "times" - {
      "chooseActionPrefixesChosenNames" - {
        val d = Dsl[Unit, Unit, Unit]
        val doX = d.action("DoX")(_ => ())
        val chosen = d.chooseAction("Pick")(_ => doX).times(3)
        val r = Plan.action(chosen).withoutObserver.withoutState.withoutRef.run()
        assertRun(r,
          """
            |✓ Pick (3 times)
            |  ✓ [1/3] DoX
            |  ✓ [2/3] DoX
            |  ✓ [3/3] DoX
            |✓ All pass.
            |Performed 3 actions, 0 checks.
          """.stripMargin)
      }

      "chooseActionEmptyPrefixesChoiceName" - {
        val d = Dsl[Unit, Unit, Unit]
        val chosen = d.chooseAction("Pick")(_ => d.emptyAction).times(2)
        val r = Plan.action(chosen).withoutObserver.withoutState.withoutRef.run()
        assertRun(r,
          """
            |✓ Pick (2 times)
            |  ✓ [1/2] Pick
            |  ✓ [2/2] Pick
            |✓ All pass.
            |Performed 0 actions, 0 checks.
          """.stripMargin)
      }

      "failZeroTimesSkips" - {
        val d = Dsl[Unit, Unit, Unit]
        val failed0 = d.fail("Boom")("err").times(0)
        val r = Plan.action(failed0).withoutObserver.withoutState.withoutRef.run()
        assertEq(r.failed, false)
        assertEq(r.result, Result.Skip)
        assertRun(r,
          """
            |- Boom (0 times)
            |- All skipped.
          """.stripMargin)
      }

      "failPositiveTimesPrefixesName" - {
        val d = Dsl[Unit, Unit, Unit]
        val failed2 = d.fail("Boom")("err").times(2)
        val r = Plan.action(failed2).withoutObserver.withoutState.withoutRef.run()
        assertEq(r.failed, true)
        assertRun(r,
          """
            |✘ Boom (2 times)
            |  ✘ [1/2] Boom -- err
            |  - [2/2] Boom
            |Performed 0 actions, 0 checks.
          """.stripMargin)
      }
    }

    "realOrder" - {
      var i = 0
      val dsl = Dsl[Unit, Unit, Unit]
      val plan = Plan.action(
        dsl.test("Before")(_ => i == 0)
          +> dsl.action("Inc")(_ => i += 1)
          +> dsl.test("After")(_ => i == 1))

      val test = plan.withoutState.withoutObserver
      assertRun(test.withoutRef.run(),
        """
          |✓ Inc
          |  ✓ Pre-conditions
          |    ✓ Before
          |  ✓ Action
          |  ✓ Post-conditions
          |    ✓ After
          |✓ All pass.
          |Performed 1 action, 2 checks.
        """.stripMargin)
    }

    "deltaInvariantReporting" - {
      "onlyDelta" - {
        var i = 0
        val dsl = Dsl[Unit, Unit, Unit]
        val action = dsl.action("Inc")(_ => i += 1)
        val deltaInv = dsl.testAround("InvDelta")((_, _) => true)
        val plan = Plan.action(action).addInvariants(deltaInv)
        val test = plan.withoutState.withoutObserver
        assertRun(test.withoutRef.run(),
          """
            |✓ Inc
            |  ✓ Action
            |  ✓ Invariants
            |    ✓ InvDelta
            |✓ All pass.
            |Performed 1 action, 1 check.
          """.stripMargin)
      }

      "withPostCond" - {
        var i = 0
        val dsl = Dsl[Unit, Unit, Unit]
        val action = dsl.action("Inc")(_ => i += 1) +> dsl.test("PostCond")(_ => true)
        val deltaInv = dsl.testAround("InvDelta")((_, _) => true)
        val plan = Plan.action(action).addInvariants(deltaInv)
        val test = plan.withoutState.withoutObserver
        assertRun(test.withoutRef.run(),
          """
            |✓ Inc
            |  ✓ Action
            |  ✓ Post-conditions
            |    ✓ PostCond
            |  ✓ Invariants
            |    ✓ InvDelta
            |✓ All pass.
            |Performed 1 action, 2 checks.
          """.stripMargin)
      }

      "aroundPreRunsBeforeAction" - {
        var state = 0
        var actionRan = false
        val dsl = Dsl[Unit, Int, Unit]
        val check = dsl.around("Recorded pre-state")(os => {
          assert(!actionRan)
          os.obs
        })((before, os) => {
          assert(actionRan)
          if (before == 0 && os.obs == 1) None else Some(s"Expected 0 -> 1, got $before -> ${os.obs}")
        })
        val action = dsl.action("Inc")(_ => {
          actionRan = true
          state = 1
        }) +> check
        val plan = Plan.action(action)
        val test = plan.withoutState.withObserver(dsl.observer(_ => state))
        val report = test.withoutRef.run()
        assert(report.result == Result.Pass)
      }
    }

    "callbacks" - {
      "before" - {
        var events = Vector.empty[String]
        val cb = dsl.callbacks.aroundActions.before((_, name) => events :+= s"before:${name.value}")
        val actOk = dsl.action("ok")(_ => events :+= "run:ok")
        val actCrash = dsl.action("crash")(_ => { events :+= "run:crash"; sys.error("boom") })
        Plan.action(actOk >> actCrash).withObserver(dsl.observer(_.s)).withoutState.withRef(newState).withCallbacks(cb).run()
        assertEq(events, Vector(
          "before:ok",
          "run:ok",
          "before:crash",
          "run:crash",
        ))
      }

      "after" - {
        var events = Vector.empty[(String, Option[String])]
        val cb = dsl.callbacks.aroundActions.after((_, name, err) => events :+= (name.value -> err))
        val actOk = dsl.action("ok")(_ => ())
        val actFail = dsl.action("fail").attempt(_ => Some("err"))
        val actCrash = dsl.action("crash")(_ => sys.error("boom"))
        Plan.action(actOk >> actFail).withObserver(dsl.observer(_.s)).withoutState.withRef(newState).withCallbacks(cb).run()
        Plan.action(actCrash).withObserver(dsl.observer(_.s)).withoutState.withRef(newState).withCallbacks(cb).run()
        assertEq(events, Vector(
          "ok" -> None,
          "fail" -> Some("err"),
          "crash" -> Some("java.lang.RuntimeException: boom"),
        ))
      }
    }

    "singlePrepare" - {
      import scala.concurrent.duration._

      "whenException" - {
        val d = Dsl[Unit, Unit, Unit]
        val act = d.action("act")(_ => ()).when(_ => sys.error("when boom"))
        val report = Plan.action(act).withoutObserver.withoutState.withoutRef.run()
        assert(report.failed)
        assertEq(report.failure.map(_.failure), Some("java.lang.RuntimeException: when boom"))
      }

      "pmapRException" - {
        val d = Dsl[Unit, Unit, Unit]
        val act = d.action("act")(_ => ()).pmapR[Unit](_ => sys.error("pmapR boom"))
        val report = Plan.action(act).withoutObserver.withoutState.withoutRef.run()
        assert(report.failed)
        assertEq(report.failure.map(_.failure), Some("java.lang.RuntimeException: pmapR boom"))
      }

      "evaluatedOnceWhenNoRetry" - {
        var calls = 0
        val d = Dsl[Unit, Unit, Unit]
        val act = d.action("act")(_ => ()).when { _ =>
          calls += 1
          true
        }
        val report = Plan.action(act).withoutObserver.withoutState.withoutRef.run()
        assert(!report.failed)
        assertEq(calls, 1)
      }

      "exceptionAfterPreCheckRetry" - {
        var obsCall = 0
        val d = Dsl[Unit, Int, Unit]
        val obs = d.observer { _ =>
          obsCall += 1
          obsCall
        }
        val v = d.focus("v").value(_.obs)
        val act = (d.action("act")(_ => ()) <+ v.assert(2)).when { ros =>
          if (ros.obs == 1) true
          else sys.error("when retry boom")
        }
        val policy = Retry.Policy.fixedIntervalAndAttempts(Duration.Zero, 1)
        val report = Plan.action(act).withObserver(obs).withoutState.withRetryPolicy(policy).withoutRef.run()
        assert(report.failed)
        assertEq(report.failure.map(_.failure), Some("java.lang.RuntimeException: when retry boom"))
      }

      "exceptionWithRetryAndObsFail" - {
        var obsCall = 0
        val d = Dsl[Unit, Int, Unit]
        val obs = d.observer.attempt { _ =>
          obsCall += 1
          if (obsCall == 1) Right(1) else Left("obs err")
        }
        val act = d.action("act")(_ => ()).when(_ => sys.error("when boom"))
        val policy = Retry.Policy.fixedIntervalAndAttempts(Duration.Zero, 1)
        val report = Plan.action(act).withObserver(obs).withoutState.withRetryPolicy(policy).withoutRef.run()
        assert(report.failed)
        assertEq(report.failure.map(_.failure), Some("java.lang.RuntimeException: when boom"))
      }
    }

    "lazyEffectAndTimed" - {
      import java.time.Instant
      import teststate.data.{Left => OrLeft, Or, Right => OrRight}

      type Thunk[A] = () => A
      def mkThunkEM(clock: () => Long, onSchedule: Instant => Unit = _ => ()): ExecutionModel[Thunk] = new ExecutionModel[Thunk] {
        override def point[A](a: => A): Thunk[A] = () => a
        override def pure[A](a: A): Thunk[A] = () => a
        override def map[A, B](fa: Thunk[A])(f: A => B): Thunk[B] = () => f(fa())
        override def flatMap[A, B](fa: Thunk[A])(f: A => Thunk[B]): Thunk[B] = () => f(fa())()
        override def tailrec[A, B](a: A)(rec: A => Thunk[A Or B]): Thunk[B] = () =>
          ExecutionModel.Immediate.tailrec[A, B](a)(x => rec(x)())
        override def tailrecA[A](a: A)(stop: A => Boolean)(rec: A => Thunk[A]): Thunk[A] = () =>
          ExecutionModel.Immediate.tailrecA[A](a)(stop)(x => rec(x)())
        override def recover[E, A](f: => Thunk[Failure[E] Or A])(implicit attempt: ErrorHandler[E]): Thunk[Failure[E] Or A] = () =>
          attempt.recover(f(), OrLeft(_))
        override def attempt[A](f: => Thunk[A]): Thunk[Or[Throwable, A]] = () =>
          try OrRight(f()) catch { case t: Throwable => OrLeft(t) }
        override def now: Thunk[Instant] = () => Instant.ofEpochMilli(clock())
        override def schedule[A](task: => Thunk[A], startAt: Instant): Thunk[A] = () => {
          onSchedule(startAt)
          task()
        }
        override def doFinally[A, B](main: => Thunk[A], last: => Thunk[B]): Thunk[A] = () =>
          try main() finally { val _ = last() }
      }

      "freshRefAndStatsPerRun" - {
        implicit val em: ExecutionModel[Thunk] = mkThunkEM(() => System.currentTimeMillis())
        var refCount = 0
        var observedRefs = Vector.empty[Int]

        val d = Dsl.full[Thunk, Int, Int, Unit, String]
        val act = d.action("act")(ros => () => { observedRefs :+= ros.ref })
        val runF = Plan.action(act).withObserver(d.observer.pure(identity)).withoutState
          .withLazyRef { refCount += 1; refCount }
          .run()

        assertEq(refCount, 0)
        val r1 = runF()
        val r2 = runF()
        assert(!r1.failed)
        assert(!r2.failed)
        assertEq(refCount, 2)
        assertEq(observedRefs, Vector(1, 2))
        assertEq(r1.stats.performedActions, 1)
        assertEq(r2.stats.performedActions, 1)
      }

      "timedUsesExecutionModelNow" - {
        var clockMillis = 1000L
        implicit val em: ExecutionModel[Thunk] = mkThunkEM(() => clockMillis)
        var measuredMs = Option.empty[Long]

        val d = Dsl.full[Thunk, Unit, Unit, Unit, String]
        val act = d.action("act")(_ => () => { clockMillis += 250L })
        val cb = d.callbacks.aroundActions.timed((_, _, _, dur) => () => { measuredMs = Some(dur.toMillis) })
        val report = Plan.action(act).withoutObserver.withoutState.withoutRef.withCallbacks(cb).run()()

        assert(!report.failed)
        assertEq(measuredMs, Some(250L))
      }

      "refRetryUsesExecutionModelSchedule" - {
        import scala.concurrent.duration._
        var scheduleCalls = 0
        var refAttempts = 0
        implicit val em: ExecutionModel[Thunk] = mkThunkEM(() => 1000L, _ => scheduleCalls += 1)

        val d = Dsl.full[Thunk, Int, Int, Unit, String]
        val act = d.action("act")(_ => () => ())
        val policy = Retry.Policy.fixedIntervalAndAttempts(10.millis, 3)
        val report = Plan.action(act)
          .withObserver(d.observer.pure(identity))
          .withoutState
          .withRetryPolicy(policy)
          .withLazyRef {
            refAttempts += 1
            if (refAttempts < 3) sys.error("not ready") else 42
          }
          .run()()

        assert(!report.failed)
        assertEq(refAttempts, 3)
        assertEq(scheduleCalls, 2)
        assertEq(report.stats.retries, 2)
      }
    }

    "uniqueListBuilder" - {
      import teststate.run.Runner
      final class Box(val n: Int)

      "empty" - {
        val b = new Runner.UniqueListBuilder[Box]
        assert(b.result().isEmpty)
        assert(b.iterator().isEmpty)
      }

      "singleAndDuplicate" - {
        val b = new Runner.UniqueListBuilder[Box]
        val x = new Box(1)
        b += x
        b += x
        assertEq(b.result().map(_.n), List(1))
        assertEq(b.iterator().map(_.n).toList, List(1))
      }

      "multiplePreservesOrderAndRefEq" - {
        val b = new Runner.UniqueListBuilder[Box]
        val x1 = new Box(1)
        val x2 = new Box(1)
        val y  = new Box(2)
        b += x1
        b += x1
        b += y
        b += x2
        b += y
        val res = b.result()
        assertEq(res.length, 3)
        assert(res(0) eq x1)
        assert(res(1) eq y)
        assert(res(2) eq x2)
      }
    }

    "actionStackOrderAndEmptyCoProducts" - {
      val d = Dsl[Unit, Unit, Vector[String]]
      def step(s: String): d.Actions = d.action(s)(_ => ()).updateState(_ :+ s)

      val nested: d.Actions =
        step("1") >>
          d.chooseAction("expand1")(_ => step("2a") >> step("2b") >> d.chooseAction("empty")(_ => d.emptyAction)) >>
          d.chooseAction("expand2")(_ => step("3a") >> step("3b")) >>
          step("4")

      val r = Plan.action(nested).withoutObserver.withInitialState(Vector.empty).withoutRef.run()
      assertEq(r.result, Result.Pass)
      assertEq(r.history.steps.map(_.name.value), Vector("1", "2a", "2b", "empty", "3a", "3b", "4", "All pass."))
    }

  }
}

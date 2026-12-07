package teststate

import teststate.Exports.{testStateAssertionSettings => _, _}
import teststate.TestUtil._
import utest._

object OutputTest extends TestSuite {

  val dsl = Dsl[Unit, Unit, Unit]
  import dsl.{emptyAction, emptyInvariant}

  def mockAction(name: String) = dsl.action(name)(_ => ())
  def mockPoint (name: String) = dsl.point(name)(_ => None)
  def mockAround(name: String) = dsl.around(name)(_ => ())((_, _) => None)

  val action    = mockAction("Press button.")
  val action2   = mockAction("Pull lever.")
  val actionF   = dsl.action("Press button!").attempt(_ => Some("BUTTON'S BROKEN"))
  val actionFN  = dsl.action("Press button!").attempt(_ => Some("This has\nmultiple\nlines!!"))
  val actionG   = (action >> action2).group("Groupiness.")
  val actionGF1 = (actionF >> action2).group("Groupiness.")
  val actionGF2 = (action >> actionF).group("Groupiness.")
  val actionGS  = actionG.skip
  val actionS   = action.skip
  val action2S  = action2.skip

  val checkPoint   = mockPoint("Check stuff.")
  val checkPoint2  = mockPoint("Check more stuff.")
  val checkPointF  = dsl.point("Check failure.")(_ => Some("Shit broke!"))
  val checkAround  = mockAround("Button count increased.")
  val checkAroundF = dsl.around("Button count increased.")(_ => ())((_, _) => Some("2 != 3"))

  val checkOS = dsl.focus("Hurp").obsAndState(_ => 1, _ => 1).assert.equal

  val i12 = mockPoint("Invariant 1") & mockPoint("Invariant 2")

  val sub1 =
    Plan(
      mockAction("SubAction!") addCheck mockAround("Sub around-check"),
      mockPoint("Sub-invariant 1"))
    .addInvariants(mockPoint("Sub-invariant 2"))
    .asAction("SubTest!")

  val sub2 =
    sub1
      .addCheck(mockPoint("Sub-pre").before)
      .addCheck(mockPoint("Sub-post").after)
      .addCheck(mockAround("Sub-delta"))

  def test(a: dsl.Actions, i: dsl.Invariants)(expect: String): Unit = {
    val r = Plan(a, i).withoutState.withoutObserver.withoutRef.run()
    assertRun(r, expect)
  }

  override def tests = Tests {

    "empty" - {
      "empty" - test(emptyAction, emptyInvariant)("- Nothing to do.")

      "before" - test(emptyAction addCheck checkPoint.before, emptyInvariant)(
        """
          |✓ 0 actions.
          |  ✓ Pre-conditions
          |    ✓ Check stuff.
          |✓ All pass.
          |Performed 0 actions, 1 check.
        """.stripMargin)

      "after" - test(emptyAction addCheck checkPoint.after, emptyInvariant)(
        """
          |✓ 0 actions.
          |  ✓ Post-conditions
          |    ✓ Check stuff.
          |✓ All pass.
          |Performed 0 actions, 1 check.
        """.stripMargin)

      "around" - test(emptyAction addCheck checkAround, emptyInvariant)(
        """
          |✓ 0 actions.
          |  ✓ Post-conditions
          |    ✓ Button count increased.
          |✓ All pass.
          |Performed 0 actions, 1 check.
        """.stripMargin)

      "beforeAfter" - test(emptyAction addCheck checkPoint.after addCheck checkPoint2.before, emptyInvariant)(
        """
          |✓ 0 actions.
          |  ✓ Pre-conditions
          |    ✓ Check more stuff.
          |  ✓ Post-conditions
          |    ✓ Check stuff.
          |✓ All pass.
          |Performed 0 actions, 2 checks.
        """.stripMargin)

      "state" - {
        val dsl = Dsl[Unit, Unit, Int]
        val s = dsl.focus("state").value(_.state)

        val r = Plan.action(
          s.assert(3) +> dsl.emptyAction.updateState(_ + 1) // 3 -> 4
            >> dsl.emptyAction.updateState(_ + 3) // -> 7
            >> dsl.emptyAction.updateState(_ + 7) +> s.assert(14) // -> 14
        ).withoutObserver.withInitialState(3).withoutRef.run()
        assertRun(r,
          """
            |✓ Update state.
            |  ✓ Pre-conditions
            |    ✓ state should be 3.
            |  ✓ Action
            |✓ Update state.
            |✓ Update state.
            |  ✓ Action
            |  ✓ Post-conditions
            |    ✓ state should be 14.
            |✓ All pass.
            |Performed 3 actions, 2 checks.
          """.stripMargin)
      }

      "chooseBefore" - {
        val chooseEmpty = dsl.chooseAction("nada")(_ => emptyAction)
        test(chooseEmpty >> action, emptyInvariant)(
          """
            |✓ nada
            |✓ Press button.
            |✓ All pass.
            |Performed 1 action, 0 checks.
          """.stripMargin)
      }
    }

    "invariants" - {
      def t(i: dsl.Invariants)(expect: String) = test(emptyAction, i)(expect)
      "pass" - {
        "simplest" - t(checkPoint)(
          """
            |✓ Initial state.
            |  ✓ Check stuff.
            |✓ All pass.
            |Performed 0 actions, 1 check.
          """.stripMargin)

        "multiple" - t(checkPoint & checkPoint2)(
          """
            |✓ Initial state.
            |  ✓ Check stuff.
            |  ✓ Check more stuff.
            |✓ All pass.
            |Performed 0 actions, 2 checks.
          """.stripMargin)

        "coproduct" - t(dsl.chooseInvariant("Who knows?!")(_ => checkPoint))(
          """
            |✓ Initial state.
            |  ✓ Check stuff.
            |✓ All pass.
            |Performed 0 actions, 1 check.
          """.stripMargin)
      }
      "fail" - {
        "single" - t(checkPointF)(
          """
            |✘ Initial state.
            |  ✘ Check failure. -- Shit broke!
            |Performed 0 actions, 1 check.
          """.stripMargin)

        "first" - t(checkPointF & checkPoint2)(
          """
            |✘ Initial state.
            |  ✘ Check failure. -- Shit broke!
            |  ✓ Check more stuff.
            |Performed 0 actions, 2 checks.
          """.stripMargin)

        "second" - t(checkPoint & checkPointF)(
          """
            |✘ Initial state.
            |  ✓ Check stuff.
            |  ✘ Check failure. -- Shit broke!
            |Performed 0 actions, 2 checks.
          """.stripMargin)

        "coproduct" - t(dsl.chooseInvariantAttempt("Who knows?!")(_ => Left("Computer says no.")))(
          """
            |✘ Initial state.
            |  ✘ Who knows?! -- Computer says no.
            |Performed 0 actions, 1 check.
          """.stripMargin)
      }
    }

    "action" - {
      def t(a: dsl.Actions)(expect: String) = test(a, emptyInvariant)(expect)
      "pass" - {
        "simplest" - t(action)(
          """
            |✓ Press button.
            |✓ All pass.
            |Performed 1 action, 0 checks.
          """.stripMargin)

        "before" - t(action addCheck checkPoint.before)(
          """
            |✓ Press button.
            |  ✓ Pre-conditions
            |    ✓ Check stuff.
            |  ✓ Action
            |✓ All pass.
            |Performed 1 action, 1 check.
          """.stripMargin)

        "after" - t(action addCheck checkPoint.after)(
          """
            |✓ Press button.
            |  ✓ Action
            |  ✓ Post-conditions
            |    ✓ Check stuff.
            |✓ All pass.
            |Performed 1 action, 1 check.
          """.stripMargin)

        "around" - t(action addCheck checkAround)(
          """
            |✓ Press button.
            |  ✓ Action
            |  ✓ Post-conditions
            |    ✓ Button count increased.
            |✓ All pass.
            |Performed 1 action, 1 check.
          """.stripMargin)

        "beforeAfter" - t(action addCheck checkPoint.after addCheck checkPoint2.before)(
          """
            |✓ Press button.
            |  ✓ Pre-conditions
            |    ✓ Check more stuff.
            |  ✓ Action
            |  ✓ Post-conditions
            |    ✓ Check stuff.
            |✓ All pass.
            |Performed 1 action, 2 checks.
          """.stripMargin)
      }
      "fail" - {
        "simplest" - t(actionF)(
          """
            |✘ Press button! -- BUTTON'S BROKEN
            |Performed 1 action, 0 checks.
          """.stripMargin)

        "multiline" - t(actionFN)(
          """
            |✘ Press button!
            |    This has
            |    multiple
            |    lines!!
            |Performed 1 action, 0 checks.
          """.stripMargin)

        "beforeA" - t(actionF addCheck checkPoint.before)(
          """
            |✘ Press button!
            |  ✓ Pre-conditions
            |    ✓ Check stuff.
            |  ✘ Action -- BUTTON'S BROKEN
            |Performed 1 action, 1 check.
          """.stripMargin)

        "multilineBeforeA" - t(actionFN addCheck checkPoint.before)(
          """
            |✘ Press button!
            |  ✓ Pre-conditions
            |    ✓ Check stuff.
            |  ✘ Action
            |      This has
            |      multiple
            |      lines!!
            |Performed 1 action, 1 check.
          """.stripMargin)

        "beforeC" - t(action addCheck checkPointF.before)(
          """
            |✘ Press button.
            |  ✘ Pre-conditions
            |    ✘ Check failure. -- Shit broke!
            |Performed 0 actions, 1 check.
          """.stripMargin)

        "afterA" - t(actionF addCheck checkPoint.after)(
          """
            |✘ Press button! -- BUTTON'S BROKEN
            |Performed 1 action, 0 checks.
          """.stripMargin)

        "afterC" - t(action addCheck checkPointF.after)(
          """
            |✘ Press button.
            |  ✓ Action
            |  ✘ Post-conditions
            |    ✘ Check failure. -- Shit broke!
            |Performed 1 action, 1 check.
          """.stripMargin)

        "around" - t(action addCheck checkAroundF)(
          """
            |✘ Press button.
            |  ✓ Action
            |  ✘ Post-conditions
            |    ✘ Button count increased. -- 2 != 3
            |Performed 1 action, 1 check.
          """.stripMargin)

        "beforeAfter1" - t(action addCheck checkPoint.after addCheck checkPointF.before)(
          """
            |✘ Press button.
            |  ✘ Pre-conditions
            |    ✘ Check failure. -- Shit broke!
            |Performed 0 actions, 1 check.
          """.stripMargin)

        "beforeAfter2" - t(actionF addCheck checkPoint.after addCheck checkPoint2.before)(
          """
            |✘ Press button!
            |  ✓ Pre-conditions
            |    ✓ Check more stuff.
            |  ✘ Action -- BUTTON'S BROKEN
            |Performed 1 action, 1 check.
          """.stripMargin)

        "beforeAfter3" - t(action addCheck checkPointF.after addCheck checkPoint2.before)(
          """
            |✘ Press button.
            |  ✓ Pre-conditions
            |    ✓ Check more stuff.
            |  ✓ Action
            |  ✘ Post-conditions
            |    ✘ Check failure. -- Shit broke!
            |Performed 1 action, 2 checks.
          """.stripMargin)
      }
    }

    "product" - {
      val a2 = action >> action2
      "before" - test(a2 addCheck checkPoint.before, emptyInvariant)(
        """
          |✓ 2 actions.
          |  ✓ Pre-conditions
          |    ✓ Check stuff.
          |  ✓ Press button.
          |  ✓ Pull lever.
          |✓ All pass.
          |Performed 2 actions, 1 check.
        """.stripMargin)

      "after" - test(a2 addCheck checkPoint.after, emptyInvariant)(
        """
          |✓ 2 actions.
          |  ✓ Press button.
          |  ✓ Pull lever.
          |  ✓ Post-conditions
          |    ✓ Check stuff.
          |✓ All pass.
          |Performed 2 actions, 1 check.
        """.stripMargin)

      "around" - test(a2 addCheck checkAround, emptyInvariant)(
        """
          |✓ 2 actions.
          |  ✓ Press button.
          |  ✓ Pull lever.
          |  ✓ Post-conditions
          |    ✓ Button count increased.
          |✓ All pass.
          |Performed 2 actions, 1 check.
        """.stripMargin)

      "beforeAfter" - test(a2 addCheck checkPoint.after addCheck checkPoint2.before, emptyInvariant)(
        """
          |✓ 2 actions.
          |  ✓ Pre-conditions
          |    ✓ Check more stuff.
          |  ✓ Press button.
          |  ✓ Pull lever.
          |  ✓ Post-conditions
          |    ✓ Check stuff.
          |✓ All pass.
          |Performed 2 actions, 2 checks.
        """.stripMargin)
    }

    "actionG" - {
      def t(a: dsl.Actions)(expect: String) = test(a, emptyInvariant)(expect)
      "pass" - {
        "simple" - t(actionG)(
          """
            |✓ Groupiness.
            |  ✓ Press button.
            |  ✓ Pull lever.
            |✓ All pass.
            |Performed 2 actions, 0 checks.
          """.stripMargin)

        "before" - t(actionG addCheck checkPoint.before)(
          """
            |✓ Groupiness.
            |  ✓ Pre-conditions
            |    ✓ Check stuff.
            |  ✓ Press button.
            |  ✓ Pull lever.
            |✓ All pass.
            |Performed 2 actions, 1 check.
          """.stripMargin)

        "after" - t(actionG addCheck checkPoint.after)(
          """
            |✓ Groupiness.
            |  ✓ Press button.
            |  ✓ Pull lever.
            |  ✓ Post-conditions
            |    ✓ Check stuff.
            |✓ All pass.
            |Performed 2 actions, 1 check.
          """.stripMargin)

        "around" - t(actionG addCheck checkAround)(
          """
            |✓ Groupiness.
            |  ✓ Press button.
            |  ✓ Pull lever.
            |  ✓ Post-conditions
            |    ✓ Button count increased.
            |✓ All pass.
            |Performed 2 actions, 1 check.
          """.stripMargin)

        "beforeAfter" - t(actionG addCheck checkPoint.before addCheck checkPoint2.after)(
          """
            |✓ Groupiness.
            |  ✓ Pre-conditions
            |    ✓ Check stuff.
            |  ✓ Press button.
            |  ✓ Pull lever.
            |  ✓ Post-conditions
            |    ✓ Check more stuff.
            |✓ All pass.
            |Performed 2 actions, 2 checks.
          """.stripMargin)
      }
      "failA1" - {
        def a = actionGF1
        "simple" - t(a)(
          """
            |✘ Groupiness.
            |  ✘ Press button! -- BUTTON'S BROKEN
            |  - Pull lever.
            |Performed 1 action, 0 checks.
          """.stripMargin)

        "before" - t(a addCheck checkPoint.before)(
          """
            |✘ Groupiness.
            |  ✓ Pre-conditions
            |    ✓ Check stuff.
            |  ✘ Press button! -- BUTTON'S BROKEN
            |  - Pull lever.
            |Performed 1 action, 1 check.
          """.stripMargin)

        "after" - t(a addCheck checkPoint.after)(
          """
            |✘ Groupiness.
            |  ✘ Press button! -- BUTTON'S BROKEN
            |  - Pull lever.
            |Performed 1 action, 0 checks.
          """.stripMargin)

        "around" - t(a addCheck checkAround)(
          """
            |✘ Groupiness.
            |  ✘ Press button! -- BUTTON'S BROKEN
            |  - Pull lever.
            |Performed 1 action, 0 checks.
          """.stripMargin)

        "beforeAfter" - t(a addCheck checkPoint.before addCheck checkPoint2.after)(
          """
            |✘ Groupiness.
            |  ✓ Pre-conditions
            |    ✓ Check stuff.
            |  ✘ Press button! -- BUTTON'S BROKEN
            |  - Pull lever.
            |Performed 1 action, 1 check.
          """.stripMargin)
      }
      "fail2" - {
        def a = actionGF2
        "simple" - t(a)(
          """
            |✘ Groupiness.
            |  ✓ Press button.
            |  ✘ Press button! -- BUTTON'S BROKEN
            |Performed 2 actions, 0 checks.
          """.stripMargin)

        "before" - t(a addCheck checkPoint.before)(
          """
            |✘ Groupiness.
            |  ✓ Pre-conditions
            |    ✓ Check stuff.
            |  ✓ Press button.
            |  ✘ Press button! -- BUTTON'S BROKEN
            |Performed 2 actions, 1 check.
          """.stripMargin)

        "after" - t(a addCheck checkPoint.after)(
          """
            |✘ Groupiness.
            |  ✓ Press button.
            |  ✘ Press button! -- BUTTON'S BROKEN
            |Performed 2 actions, 0 checks.
          """.stripMargin)

        "around" - t(a addCheck checkAround)(
          """
            |✘ Groupiness.
            |  ✓ Press button.
            |  ✘ Press button! -- BUTTON'S BROKEN
            |Performed 2 actions, 0 checks.
          """.stripMargin)

        "beforeAfter" - t(a addCheck checkPoint.before addCheck checkPoint2.after)(
          """
            |✘ Groupiness.
            |  ✓ Pre-conditions
            |    ✓ Check stuff.
            |  ✓ Press button.
            |  ✘ Press button! -- BUTTON'S BROKEN
            |Performed 2 actions, 1 check.
          """.stripMargin)
      }
    }

    "skip" - {
      "invariant" - test(action, checkPoint.skip)(
        """
          |- Initial state.
          |  - Check stuff.
          |✓ Press button.
          |  ✓ Action
          |  - Invariants
          |    - Check stuff.
          |✓ All pass.
          |Performed 1 action, 0 checks.
        """.stripMargin)

      "invariant12" - test(action, checkPoint.skip & checkPoint2)(
        """
          |✓ Initial state.
          |  - Check stuff.
          |  ✓ Check more stuff.
          |✓ Press button.
          |  ✓ Action
          |  ✓ Invariants
          |    - Check stuff.
          |    ✓ Check more stuff.
          |✓ All pass.
          |Performed 1 action, 2 checks.
        """.stripMargin)

      "invariant21" - test(action, checkPoint & checkPoint2.skip)(
        """
          |✓ Initial state.
          |  ✓ Check stuff.
          |  - Check more stuff.
          |✓ Press button.
          |  ✓ Action
          |  ✓ Invariants
          |    ✓ Check stuff.
          |    - Check more stuff.
          |✓ All pass.
          |Performed 1 action, 2 checks.
        """.stripMargin)

      "action" - test(actionS, emptyInvariant)(
        """
          |- Press button.
          |- All skipped.
        """.stripMargin)

      "actionBefore" - test(action addCheck checkPoint.before.skip, emptyInvariant)(
        """
          |✓ Press button.
          |  - Pre-conditions
          |    - Check stuff.
          |  ✓ Action
          |✓ All pass.
          |Performed 1 action, 0 checks.
        """.stripMargin)

      "actionAround" - test(action addCheck checkAround.skip, emptyInvariant)(
        """
          |✓ Press button.
          |  ✓ Action
          |  - Post-conditions
          |    - Button count increased.
          |✓ All pass.
          |Performed 1 action, 0 checks.
        """.stripMargin)

      "actionAfter" - test(action addCheck checkPoint.after.skip, emptyInvariant)(
        """
          |✓ Press button.
          |  ✓ Action
          |  - Post-conditions
          |    - Check stuff.
          |✓ All pass.
          |Performed 1 action, 0 checks.
        """.stripMargin)

      "group" - test(actionGS, emptyInvariant)(
        """
          |- Groupiness.
          |- All skipped.
        """.stripMargin)

      "group1" - test((actionS >> action2).group("Groupiness."), emptyInvariant)(
        """
          |✓ Groupiness.
          |  - Press button.
          |  ✓ Pull lever.
          |✓ All pass.
          |Performed 1 action, 0 checks.
        """.stripMargin)

      "group2" - test((action >> action2S).group("Groupiness."), emptyInvariant)(
        """
          |✓ Groupiness.
          |  ✓ Press button.
          |  - Pull lever.
          |✓ All pass.
          |Performed 1 action, 0 checks.
        """.stripMargin)

      "group12" - test((actionS >> action2S).group("Groupiness."), emptyInvariant)(
        """
          |- Groupiness.
          |  - Press button.
          |  - Pull lever.
          |- All skipped.
        """.stripMargin)
    }

    "subtest" - {
      "simple" - test(sub1, emptyInvariant)(
        """
          |✓ SubTest!
          |  ✓ Initial state.
          |    ✓ Sub-invariant 1
          |    ✓ Sub-invariant 2
          |  ✓ SubAction!
          |    ✓ Action
          |    ✓ Post-conditions
          |      ✓ Sub around-check
          |    ✓ Invariants
          |      ✓ Sub-invariant 1
          |      ✓ Sub-invariant 2
          |✓ All pass.
          |Performed 1 action, 5 checks.
        """.stripMargin)

      "withInvariants" - test(sub1, i12)(
        """
          |✓ Initial state.
          |  ✓ Invariant 1
          |  ✓ Invariant 2
          |✓ SubTest!
          |  ✓ Initial state.
          |    ✓ Sub-invariant 1
          |    ✓ Sub-invariant 2
          |  ✓ SubAction!
          |    ✓ Action
          |    ✓ Post-conditions
          |      ✓ Sub around-check
          |    ✓ Invariants
          |      ✓ Invariant 1
          |      ✓ Invariant 2
          |      ✓ Sub-invariant 1
          |      ✓ Sub-invariant 2
          |✓ All pass.
          |Performed 1 action, 9 checks.
        """.stripMargin)

      "withChecks" - test(sub2, emptyInvariant)(
        """
          |✓ SubTest!
          |  ✓ Pre-conditions
          |    ✓ Sub-pre
          |  ✓ Initial state.
          |    ✓ Sub-invariant 1
          |    ✓ Sub-invariant 2
          |  ✓ SubAction!
          |    ✓ Action
          |    ✓ Post-conditions
          |      ✓ Sub around-check
          |    ✓ Invariants
          |      ✓ Sub-invariant 1
          |      ✓ Sub-invariant 2
          |  ✓ Post-conditions
          |    ✓ Sub-delta
          |    ✓ Sub-post
          |✓ All pass.
          |Performed 1 action, 8 checks.
        """.stripMargin)

      "chain" - {
        def sub(n: Int, hasAction: Boolean) =
          Plan(
            if (hasAction) mockAction(s"SubAction $n") else dsl.emptyAction,
            mockPoint(s"Sub #$n invariant")
          ).asAction(s"Sub#$n")

        val t = sub(1, false) >> sub(2, true) >> sub(3, false) >> sub(4, true)
        test(t, mockPoint("Base invariant"))(
          """
            |✓ Initial state.
            |  ✓ Base invariant
            |✓ Sub#1
            |  ✓ Initial state.
            |    ✓ Sub #1 invariant
            |✓ Sub#2
            |  ✓ Initial state.
            |    ✓ Sub #2 invariant
            |  ✓ SubAction 2
            |    ✓ Action
            |    ✓ Invariants
            |      ✓ Base invariant
            |      ✓ Sub #2 invariant
            |✓ Sub#3
            |  ✓ Initial state.
            |    ✓ Sub #3 invariant
            |✓ Sub#4
            |  ✓ Initial state.
            |    ✓ Sub #4 invariant
            |  ✓ SubAction 4
            |    ✓ Action
            |    ✓ Invariants
            |      ✓ Base invariant
            |      ✓ Sub #4 invariant
            |✓ All pass.
            |Performed 2 actions, 9 checks.
          """.stripMargin)
      }

      "nested" - {
        def sub(n: String, a: dsl.Actions) =
          Plan(a, mockPoint("Invariant: " + n)).asAction("Subtest: " + n)

        def nest(a0: Boolean, b: Boolean, a2: Boolean) = {
          val n = "" //List(a0,b,a2).map(x => if (x) "1" else "0") mkString ""
          val n1 = n + ".1"
          val n2 = n + ".2"
          var i = sub(n2, if (b) mockAction("Action: " + n2) else dsl.emptyAction)
          if (a0) i <<= mockAction("Action: " + n1 + "-0")
          if (a2) i >>= mockAction("Action: " + n1 + "-2")
          sub(n1, i)
        }

        val bi = mockPoint("Invariant: Base")

        // Verbose but I want to prove to myself I'm not making a logic error

        "000" - test(nest(false, false, false), bi)(
          """
            |✓ Initial state.
            |  ✓ Invariant: Base
            |✓ Subtest: .1
            |  ✓ Initial state.
            |    ✓ Invariant: .1
            |  ✓ Subtest: .2
            |    ✓ Initial state.
            |      ✓ Invariant: .2
            |✓ All pass.
            |Performed 0 actions, 3 checks.
          """.stripMargin)

        "111" - test(nest(true, true, true), bi)(
          """
            |✓ Initial state.
            |  ✓ Invariant: Base
            |✓ Subtest: .1
            |  ✓ Initial state.
            |    ✓ Invariant: .1
            |  ✓ Action: .1-0
            |    ✓ Action
            |    ✓ Invariants
            |      ✓ Invariant: Base
            |      ✓ Invariant: .1
            |  ✓ Subtest: .2
            |    ✓ Initial state.
            |      ✓ Invariant: .2
            |    ✓ Action: .2
            |      ✓ Action
            |      ✓ Invariants
            |        ✓ Invariant: Base
            |        ✓ Invariant: .1
            |        ✓ Invariant: .2
            |  ✓ Action: .1-2
            |    ✓ Action
            |    ✓ Invariants
            |      ✓ Invariant: Base
            |      ✓ Invariant: .1
            |✓ All pass.
            |Performed 3 actions, 10 checks.
          """.stripMargin)

        "101" - test(nest(true, false, true), bi)(
          """
            |✓ Initial state.
            |  ✓ Invariant: Base
            |✓ Subtest: .1
            |  ✓ Initial state.
            |    ✓ Invariant: .1
            |  ✓ Action: .1-0
            |    ✓ Action
            |    ✓ Invariants
            |      ✓ Invariant: Base
            |      ✓ Invariant: .1
            |  ✓ Subtest: .2
            |    ✓ Initial state.
            |      ✓ Invariant: .2
            |  ✓ Action: .1-2
            |    ✓ Action
            |    ✓ Invariants
            |      ✓ Invariant: Base
            |      ✓ Invariant: .1
            |✓ All pass.
            |Performed 2 actions, 7 checks.
          """.stripMargin)

        "010" - test(nest(false, true, false), bi)(
          """
            |✓ Initial state.
            |  ✓ Invariant: Base
            |✓ Subtest: .1
            |  ✓ Initial state.
            |    ✓ Invariant: .1
            |  ✓ Subtest: .2
            |    ✓ Initial state.
            |      ✓ Invariant: .2
            |    ✓ Action: .2
            |      ✓ Action
            |      ✓ Invariants
            |        ✓ Invariant: Base
            |        ✓ Invariant: .1
            |        ✓ Invariant: .2
            |✓ All pass.
            |Performed 1 action, 6 checks.
          """.stripMargin)

        "011" - test(nest(false, true, true), bi)(
          """
            |✓ Initial state.
            |  ✓ Invariant: Base
            |✓ Subtest: .1
            |  ✓ Initial state.
            |    ✓ Invariant: .1
            |  ✓ Subtest: .2
            |    ✓ Initial state.
            |      ✓ Invariant: .2
            |    ✓ Action: .2
            |      ✓ Action
            |      ✓ Invariants
            |        ✓ Invariant: Base
            |        ✓ Invariant: .1
            |        ✓ Invariant: .2
            |  ✓ Action: .1-2
            |    ✓ Action
            |    ✓ Invariants
            |      ✓ Invariant: Base
            |      ✓ Invariant: .1
            |✓ All pass.
            |Performed 2 actions, 8 checks.
          """.stripMargin)

        "100" - test(nest(true, false, false), bi)(
          """
            |✓ Initial state.
            |  ✓ Invariant: Base
            |✓ Subtest: .1
            |  ✓ Initial state.
            |    ✓ Invariant: .1
            |  ✓ Action: .1-0
            |    ✓ Action
            |    ✓ Invariants
            |      ✓ Invariant: Base
            |      ✓ Invariant: .1
            |  ✓ Subtest: .2
            |    ✓ Initial state.
            |      ✓ Invariant: .2
            |✓ All pass.
            |Performed 1 action, 5 checks.
          """.stripMargin)

        "001" - test(nest(false, false, true), bi)(
          """
            |✓ Initial state.
            |  ✓ Invariant: Base
            |✓ Subtest: .1
            |  ✓ Initial state.
            |    ✓ Invariant: .1
            |  ✓ Subtest: .2
            |    ✓ Initial state.
            |      ✓ Invariant: .2
            |  ✓ Action: .1-2
            |    ✓ Action
            |    ✓ Invariants
            |      ✓ Invariant: Base
            |      ✓ Invariant: .1
            |✓ All pass.
            |Performed 1 action, 5 checks.
          """.stripMargin)

        "110" - test(nest(true, true, false), bi)(
          """
            |✓ Initial state.
            |  ✓ Invariant: Base
            |✓ Subtest: .1
            |  ✓ Initial state.
            |    ✓ Invariant: .1
            |  ✓ Action: .1-0
            |    ✓ Action
            |    ✓ Invariants
            |      ✓ Invariant: Base
            |      ✓ Invariant: .1
            |  ✓ Subtest: .2
            |    ✓ Initial state.
            |      ✓ Invariant: .2
            |    ✓ Action: .2
            |      ✓ Action
            |      ✓ Invariants
            |        ✓ Invariant: Base
            |        ✓ Invariant: .1
            |        ✓ Invariant: .2
            |✓ All pass.
            |Performed 2 actions, 8 checks.
          """.stripMargin)
      }

      "singleActionName" - {
        val t = Plan.action(action addCheck checkPoint2.before).asAction("SubTest!")
        test(t, checkPoint)(
          """
            |✓ Initial state.
            |  ✓ Check stuff.
            |✓ SubTest!
            |  ✓ Press button.
            |    ✓ Pre-conditions
            |      ✓ Check more stuff.
            |    ✓ Action
            |    ✓ Invariants
            |      ✓ Check stuff.
            |✓ All pass.
            |Performed 1 action, 3 checks.
          """.stripMargin)
      }
    }

    "bulk" - {
      def set(n: String) =
        mockAction(n)
          .addCheck(mockPoint ("Pre "    + n + 1).before)
          .addCheck(mockPoint ("Pre "    + n + 2).before)
          .addCheck(mockPoint ("Post "   + n + 1).after)
          .addCheck(mockPoint ("Post "   + n + 2).after)
          .addCheck(mockAround("Around " + n + 1))
          .addCheck(mockAround("Around " + n + 2))
      val a =
        set("A") >>
        (set("B") >> set("C").skip >> set("D")).group("B ~ D") >>
        (set("E") >> set("F")).group("E & F").skip >>
        set("G")

      val all = sub1 >> a >> sub2

      test(all, i12)(
        """
          |✓ Initial state.
          |  ✓ Invariant 1
          |  ✓ Invariant 2
          |✓ SubTest!
          |  ✓ Initial state.
          |    ✓ Sub-invariant 1
          |    ✓ Sub-invariant 2
          |  ✓ SubAction!
          |    ✓ Action
          |    ✓ Post-conditions
          |      ✓ Sub around-check
          |    ✓ Invariants
          |      ✓ Invariant 1
          |      ✓ Invariant 2
          |      ✓ Sub-invariant 1
          |      ✓ Sub-invariant 2
          |✓ A
          |  ✓ Pre-conditions
          |    ✓ Pre A1
          |    ✓ Pre A2
          |  ✓ Action
          |  ✓ Post-conditions
          |    ✓ Around A1
          |    ✓ Around A2
          |    ✓ Post A1
          |    ✓ Post A2
          |  ✓ Invariants
          |    ✓ Invariant 1
          |    ✓ Invariant 2
          |✓ B ~ D
          |  ✓ B
          |    ✓ Pre-conditions
          |      ✓ Pre B1
          |      ✓ Pre B2
          |    ✓ Action
          |    ✓ Post-conditions
          |      ✓ Around B1
          |      ✓ Around B2
          |      ✓ Post B1
          |      ✓ Post B2
          |    ✓ Invariants
          |      ✓ Invariant 1
          |      ✓ Invariant 2
          |  - C
          |  ✓ D
          |    ✓ Pre-conditions
          |      ✓ Pre D1
          |      ✓ Pre D2
          |    ✓ Action
          |    ✓ Post-conditions
          |      ✓ Around D1
          |      ✓ Around D2
          |      ✓ Post D1
          |      ✓ Post D2
          |    ✓ Invariants
          |      ✓ Invariant 1
          |      ✓ Invariant 2
          |  ✓ Invariants
          |    ✓ Invariant 1
          |    ✓ Invariant 2
          |- E & F
          |✓ G
          |  ✓ Pre-conditions
          |    ✓ Pre G1
          |    ✓ Pre G2
          |  ✓ Action
          |  ✓ Post-conditions
          |    ✓ Around G1
          |    ✓ Around G2
          |    ✓ Post G1
          |    ✓ Post G2
          |  ✓ Invariants
          |    ✓ Invariant 1
          |    ✓ Invariant 2
          |✓ SubTest!
          |  ✓ Pre-conditions
          |    ✓ Sub-pre
          |  ✓ Initial state.
          |    ✓ Sub-invariant 1
          |    ✓ Sub-invariant 2
          |  ✓ SubAction!
          |    ✓ Action
          |    ✓ Post-conditions
          |      ✓ Sub around-check
          |    ✓ Invariants
          |      ✓ Invariant 1
          |      ✓ Invariant 2
          |      ✓ Sub-invariant 1
          |      ✓ Sub-invariant 2
          |  ✓ Post-conditions
          |    ✓ Sub-delta
          |    ✓ Sub-post
          |✓ All pass.
          |Performed 6 actions, 53 checks.
        """.stripMargin)
    }

    "duplicates" - {
      "invariants" - {
        test(action, checkPoint & checkPoint)(
          """
            |✓ Initial state.
            |  ✓ Check stuff.
            |✓ Press button.
            |  ✓ Action
            |  ✓ Invariants
            |    ✓ Check stuff.
            |✓ All pass.
            |Performed 1 action, 2 checks.
          """.stripMargin)
      }
      "delta" - {
        test(action.addCheck(checkAround).addCheck(checkAround), emptyInvariant)(
          """
            |✓ Press button.
            |  ✓ Action
            |  ✓ Post-conditions
            |    ✓ Button count increased.
            |✓ All pass.
            |Performed 1 action, 1 check.
          """.stripMargin)
      }
    }

    "obsAndState" - {
      "pass" - test(action addCheck checkOS.after, emptyInvariant)(
        """
          |✓ Press button.
          |  ✓ Action
          |  ✓ Post-conditions
          |    ✓ Hurp should be 1.
          |✓ All pass.
          |Performed 1 action, 1 check.
        """.stripMargin)

      "fail" - {
        // These CCs ensure correctness via .observe and .run
        case class State(s: Int)
        case class Obs(o: Int)
        val dsl = Dsl[Unit, Obs, State]
        val checkOSFail = dsl.focus("Evil").obsAndState(_.o, _.s).assert.equal
        val action = dsl.action("Press button.")(_ => ())
        val r = Plan.action(action addCheck checkOSFail.after)
          .withObserver(dsl.observer watch Obs(777))
          .withInitialState(State(666))
          .withoutRef
          .run()
        assertRun(r,
          """
            |✘ Press button.
            |  ✓ Action
            |  ✘ Post-conditions
            |    ✘ Evil should be 666. -- Got 777.
            |Performed 1 action, 1 check.
          """.stripMargin)
      }

      "failLong" - {
        case class State(s: String)
        case class Obs(o: String)
        val dsl = Dsl[Unit, Obs, State]
        val checkOSFail = dsl.focus("Evil").obsAndState(_.o, _.s).assert.equal
        val action = dsl.action("Press button.")(_ => ())
        val r = Plan.action(action addCheck checkOSFail.after)
          .withObserver(dsl.observer watch Obs("wow\nthis\nisn't\nvery\nlong..."))
          .withInitialState(State("wow\nthis\nis\nlong!"))
          .withoutRef
          .run()
        assertRun(r,
          """
            |✘ Press button.
            |  ✓ Action
            |  ✘ Post-conditions
            |    ✘ Evil should be:
            |        wow
            |        this
            |        is
            |        long!
            |      Got:
            |        wow
            |        this
            |        isn't
            |        very
            |        long...
            |Performed 1 action, 1 check.
          """.stripMargin)
      }
    }

    "existenceOfAround" - {
      var is = List(1, 2, 3)
      val dsl = Dsl[Unit, List[Int], Boolean]
      val a = dsl.action("Remove 2")(_ => is = List(1, 3)).updateState(_ => false)
      val c = dsl.focus("X").collection(_.obs).assert.existenceOf(2)(_.state)
      val r = Plan.action(a addCheck c.beforeAndAfter)
        .withObserver(dsl.observer watch is)
        .withInitialState(true)
        .withoutRef
        .run()
      assertRun(r,
        """
          |✓ Remove 2
          |  ✓ Pre-conditions
          |    ✓ X should contain 2.
          |  ✓ Action
          |  ✓ Post-conditions
          |    ✓ X shouldn't contain 2.
          |✓ All pass.
          |Performed 1 action, 2 checks.
        """.stripMargin)
    }

    "named" - {
      "pass" - {
        val r = Plan(dsl.emptyAction, checkPoint).named("Beauty").withoutState.withoutObserver.withoutRef.run()
        assertRun(r,
          """
            |✓ Beauty
            |  ✓ Initial state.
            |    ✓ Check stuff.
            |  ✓ All pass.
            |Performed 0 actions, 1 check.
          """.stripMargin)
      }
      "fail" - {
        val r = Plan(dsl.emptyAction, checkPointF).named("Sorrow").withoutState.withoutObserver.withoutRef.run()
        assertRun(r,
          """
            |✘ Sorrow
            |  ✘ Initial state.
            |    ✘ Check failure. -- Shit broke!
            |Performed 0 actions, 1 check.
          """.stripMargin)
      }
    }

    // After a failure, the ROS shouldn't be used to try to evaluate future action names.
    // It will usually be wrong data, thus providing misleading names; sometimes it even crashes.
    "namesAfterFailure" - {
      val x = dsl.action(NameFn[Any]("X:" + _))(_ => ???)
      val y = dsl.chooseAction(NameFn[Any]("Y:" + _))(_ => ???)
      test(actionF >> x >> y, dsl.emptyInvariant)(
        """
          |✘ Press button! -- BUTTON'S BROKEN
          |- X:None
          |- Y:None
          |Performed 1 action, 0 checks.
        """.stripMargin)
    }

    "contextualiseChooseActionOnEmpty" - {
      val a = dsl.chooseAction(NameFn {
        case None    => "A"
        case Some(_) => "B"
      }) { _ =>
        dsl.emptyAction
      }
      test(a, dsl.emptyInvariant)(
        """
          |✓ B
          |✓ All pass.
          |Performed 0 actions, 0 checks.
        """.stripMargin)
    }

    "formatDuration" - {
      import scala.concurrent.duration._
      import teststate.run.ReportFormat
      val f = ReportFormat.Default.StatsFormat.formatDuration(1)

      "nanos0"     - assertEq(f(0.nanos), "0 ns")
      "nanos500"   - assertEq(f(500.nanos), "500 ns")
      "micros1"    - assertEq(f(1.micros), "1 μs")
      "micros450"  - assertEq(f(450.micros), "450 μs")
      "micros999"  - assertEq(f(999.micros), "999 μs")
      "millis1"    - assertEq(f(1.millis), "1 ms")
      "millis500"  - assertEq(f(500.millis), "500 ms")
      "seconds2"   - assertEq(f(2.seconds), "2.0 sec")
      "seconds3_5" - assertEq(f(3500.millis), "3.5 sec")
    }

    "addColourPreservesIndent" - {
      import teststate.run.ReportFormat
      val custom = ReportFormat.Default.uncoloured.copy(indent = "    ")
      val coloured = ReportFormat.Default.addColour(custom)
      assertEq(coloured.indent, "    ")
    }

    "multilineStepIndent" - {
      val a = dsl.action("Line 1\nLine 2")(_ => ())

      "root" - {
        test(a, dsl.emptyInvariant)(
          """
            |✓ Line 1
            |  Line 2
            |✓ All pass.
            |Performed 1 action, 0 checks.
          """.stripMargin)
      }

      "inGroup" - {
        test(a.group("Grp"), dsl.emptyInvariant)(
          """
            |✓ Grp
            |  ✓ Line 1
            |    Line 2
            |✓ All pass.
            |Performed 1 action, 0 checks.
          """.stripMargin)
      }

      "customIndent" - {
        val r = Plan.action(a.group("Grp")).withoutObserver.withoutState.withoutRef.run()
        val fmt = inspectionBaseSettings.copy(indent = "    ").alwaysShowChildren
        assertMultiline(
          r.format(fmt).trim,
          """
            |✓ Grp
            |    ✓ Line 1
            |      Line 2
            |✓ All pass.
            |Performed 1 action, 0 checks.
          """.stripMargin.trim)
      }
    }

  }
}

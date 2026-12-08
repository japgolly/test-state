package teststate

import teststate.Exports._
import teststate.TestUtil._
import teststate.core.Around
import teststate.data._
import utest._

object DslTest extends TestSuite {

  val dsl = Dsl[Unit, Unit, Unit]

//  def extract1[A, B](s: Sack[A, B]): B =
//     s match {
//       case Sack.Value(b) => b
//       case x => sys error ("Got: " + x)
//     }
//
//  def extract1E[A, B, E](s: SackE[A, B, E]): B =
//    extract1(s) match {
//      case Right(b) => b
//      case Left(e) => sys error e.toString
//    }

  def extractAroundDelta1[O, S, E](c: Arounds[O, S, E]): Around.DeltaA[OS[O, S], E] =
    c match {
      case Sack.Value(Right(Around.Delta(d))) => d
      case _ => sys error ("What? " + c)
    }

  def extractPoint1[O, S, E](c: Points[O, S, E]): teststate.core.Point[OS[O, S], E] =
    c match {
      case Sack.Value(Right(p)) => p
      case _ => sys error ("What? " + c)
    }

  def testName[O, S, E](c: Arounds[O, S, E], expectF: String, expectC: String): Unit = {
    val n = extractAroundDelta1(c).name
    assertEq(n(None).value, expectF)
    assertEq(n(Some(BeforeAfter(null, null))).value, expectC)
  }

  override def tests = Tests {

    "changeTo" - {
      "pos" - testName(dsl.focus("Counter").value(_ => 7).assert.changeTo(_ + 1),
        "Counter should be <?>.",
        "Counter should be 8.")

      "neg" - testName(dsl.focus("Counter").value(_ => 7).assert.not.changeTo(_ + 1),
        "Counter shouldn't be <?>.",
        "Counter shouldn't be 8.")

      // TODO Didn't catch. Try using changeTo in multiple actions and verify final history. Might be Name strictness.
    }

    "incrementBy" - {
      "pos" - testName(dsl.focus("Counter").value(_ => 7).assert.increaseBy(2),
        "Counter should increase by 2.",
        "Counter should increase by 2.")
//        "Counter should be 9.")

      "neg" - testName(dsl.focus("Counter").value(_ => 7).assert.not.increaseBy(2),
        "Counter shouldn't increase by 2.",
        "Counter shouldn't increase by 2.")
//        "Counter shouldn't be 9.")
    }

    "decrementBy" - {
      "pos" - testName(dsl.focus("Counter").value(_ => 7).assert.decreaseBy(2),
        "Counter should decrease by 2.",
        "Counter should decrease by 2.")
//        "Counter should be 5.")

      "neg" - testName(dsl.focus("Counter").value(_ => 7).assert.not.decreaseBy(2),
        "Counter shouldn't decrease by 2.",
        "Counter shouldn't decrease by 2.")
//        "Counter shouldn't be 5.")
    }

    "testAround" - {
      val dsl = Dsl[Unit, Unit, Int]
      val inc = dsl.action("inc")(_ => ()).updateState(_ + 1)
      val check = dsl.testAround("inc by 1", (before, after) => s"${before.state} -> ${after.state}")(
        (before, after) => after.state - before.state == 1)
      val report = Plan.action(inc +> check).withoutObserver.withInitialState(10).withoutRef.run()
      report.assert()
    }

    "equalWhenDefined" - {
      val os = OS((), ())
      "none" - {
        val p = dsl.focus("Counter").value(_ => 7).assert.equalWhenDefined(None)
        val point = extractPoint1(p)
        assertEq(point.name(None).value, "Counter should be <?>.")
        val result = point.test(os)
        assert(result == Skipped)
      }
      "noneNeg" - {
        val p = dsl.focus("Counter").value(_ => 7).assert.not.equalWhenDefined(None)
        val point = extractPoint1(p)
        assertEq(point.name(None).value, "Counter shouldn't be <?>.")
        val result = point.test(os)
        assert(result == Skipped)
      }
      "some" - {
        val p = dsl.focus("Counter").value(_ => 7).assert.equalWhenDefined(Some(7))
        val point = extractPoint1(p)
        assertEq(point.name(None).value, "Counter should be 7.")
        val result = point.test(os)
        assert(result == Tri.pass)
      }
    }

    "equalByWhenDefined" - {
      val os = OS((), ())
      "none" - {
        val p = dsl.focus("Counter").value(_ => 7).assert.equalByWhenDefined(_ => None)
        val point = extractPoint1(p)
        assertEq(point.name(None).value, "Counter should be <?>.")
        assertEq(point.name(Some(os)).value, "Counter should be <?>.")
        val result = point.test(os)
        assert(result == Skipped)
      }
      "noneNeg" - {
        val p = dsl.focus("Counter").value(_ => 7).assert.not.equalByWhenDefined(_ => None)
        val point = extractPoint1(p)
        assertEq(point.name(None).value, "Counter shouldn't be <?>.")
        assertEq(point.name(Some(os)).value, "Counter shouldn't be <?>.")
        val result = point.test(os)
        assert(result == Skipped)
      }
      "someMatch" - {
        val p = dsl.focus("Counter").value(_ => 7).assert.equalByWhenDefined(_ => Some(7))
        val point = extractPoint1(p)
        assertEq(point.name(None).value, "Counter should be <?>.")
        assertEq(point.name(Some(os)).value, "Counter should be 7.")
        val result = point.test(os)
        assert(result == Tri.pass)
      }
      "someMismatch" - {
        val p = dsl.focus("Counter").value(_ => 7).assert.equalByWhenDefined(_ => Some(8))
        val point = extractPoint1(p)
        assertEq(point.name(None).value, "Counter should be <?>.")
        assertEq(point.name(Some(os)).value, "Counter should be 8.")
        val result = point.test(os)
        assert(result match { case Failed(_) => true; case _ => false })
      }
      "runner" - {
        val dsl = Dsl[Unit, Int, Unit]
        val check = dsl.focus("num").value(_.obs).assert.equalByWhenDefined(_ => None)
        val action = dsl.action("act")(_ => ()) +> check
        val report = Plan.action(action).withObserver(dsl.observer.watch(123)).withoutState.withoutRef.run()
        val text = report.format(Report.Format.Default.uncolouredAscii.alwaysShowChildren)
        assertContains(text, "[skip] num should be <?>.")
        assertEq(report.stats.performedChecks, 0)
      }
    }

    "focusOption" - {
      val os = OS((), ())

      "assertString" - {
        val p = dsl.focus("Title").option(_ => Option("hello")).assert(Some("hello"))
        val point = extractPoint1(p)
        assertEq(point.name(None).value, """Title should be Some("hello").""")
        assert(point.test(os) == Tri.pass)
      }

      "equalString" - {
        val focus = dsl.focus("Title").option(_ => Option("hello"))
        val pos = extractPoint1(focus.assert.equal(Some("hello")))
        assertEq(pos.name(None).value, """Title should be Some("hello").""")
        assert(pos.test(os) == Tri.pass)

        val neg = extractPoint1(focus.assert.not.equal(Some("world")))
        assertEq(neg.name(None).value, """Title shouldn't be Some("world").""")
        assert(neg.test(os) == Tri.pass)
      }

      "equalByString" - {
        val focus = dsl.focus("Title").option(_ => Option("hello"))
        val pos = extractPoint1(focus.assert.equalBy(_ => Some("hello")))
        assertEq(pos.name(None).value, "Title should be <?>.")
        assertEq(pos.name(Some(os)).value, """Title should be Some("hello").""")
        assert(pos.test(os) == Tri.pass)

        val neg = extractPoint1(focus.assert.not.equalBy(_ => Some("world")))
        assertEq(neg.name(None).value, "Title shouldn't be <?>.")
        assertEq(neg.name(Some(os)).value, """Title shouldn't be Some("world").""")
        assert(neg.test(os) == Tri.pass)
      }

      "customDisplayA" - {
        final case class Item(id: Int)
        implicit val equalItem: Equal[Item] = Equal.by_==
        implicit val displayItem: Display[Item] = Display(i => s"Item#${i.id}")

        val focus = dsl.focus("Item").option(_ => Option(Item(42)))

        val p1 = extractPoint1(focus.assert(Some(Item(42))))
        assertEq(p1.name(None).value, "Item should be Some(Item#42).")

        val p2 = extractPoint1(focus.assert.equal(Some(Item(42))))
        assertEq(p2.name(None).value, "Item should be Some(Item#42).")

        val p3 = extractPoint1(focus.assert.equalBy(_ => Some(Item(42))))
        assertEq(p3.name(Some(os)).value, "Item should be Some(Item#42).")
      }

      "customDisplayOptionA" - {
        final case class Tag(name: String)
        implicit val equalTag: Equal[Tag] = Equal.by_==
        implicit val displayOptTag: Display[Option[Tag]] = Display(_.fold("<none>")(t => s"<${t.name}>"))

        val focus = dsl.focus("Tag").option(_ => Option(Tag("beta")))

        val p1 = extractPoint1(focus.assert(Some(Tag("beta"))))
        assertEq(p1.name(None).value, "Tag should be <beta>.")

        val p2 = extractPoint1(focus.assert.equal(None))
        assertEq(p2.name(None).value, "Tag should be <none>.")

        val p3 = extractPoint1(focus.assert.equalBy(_ => Some(Tag("beta"))))
        assertEq(p3.name(Some(os)).value, "Tag should be <beta>.")
      }
    }

    "focusColl" - {
      val os = OS((), ())

      "mapReusability" - {
        val coll = dsl.focus("Items").collection(_ => List(1, 2, 3))
        val mapped = coll.map(_ * 2)
        val res = mapped.run(os)
        assertEq(res.iterator.toList, List(2, 4, 6))
        assertEq(res.iterator.toList, List(2, 4, 6))
      }

      "filterReusability" - {
        val coll = dsl.focus("Items").collection(_ => List(1, 2, 3))
        val filtered = coll.filter(_ > 1)
        val res = filtered.run(os)
        assertEq(res.iterator.toList, List(2, 3))
        assertEq(res.iterator.toList, List(2, 3))
      }

      "elemChangesRetryWithMap" - {
        import scala.concurrent.duration._
        import teststate.run.Retry
        var items = List(1, 2)
        var postCheckAttempts = 0
        val dsl = Dsl[Unit, List[Int], Unit]
        val check = dsl.focus("Items")
          .collection((os: OS[List[Int], Unit]) => os.obs)
          .map(identity)
          .assert.elemChanges()(add = 3)
        val action = dsl.action("add 3")(_ => {
          postCheckAttempts = 0
        }) +> check
        val obs = dsl.observer.watch({
          postCheckAttempts += 1
          if (postCheckAttempts >= 2) items = List(1, 2, 3)
          items
        })
        val plan = Plan.action(action)
        val test = plan.withObserver(obs).withoutState
          .withRetryPolicy(Retry.Policy.fixedIntervalAndAttempts(Duration.Zero, 2))
        val report = test.withoutRef.run()
        report.assert()
      }

      "elemChangesRetryWithIterator" - {
        import scala.concurrent.duration._
        import teststate.run.Retry
        var items = List(1, 2)
        var postCheckAttempts = 0
        val dsl = Dsl[Unit, List[Int], Unit]
        val check = dsl.focus("Items")
          .collection((os: OS[List[Int], Unit]) => os.obs.iterator)
          .assert.elemChanges()(add = 3)
        val action = dsl.action("add 3")(_ => {
          postCheckAttempts = 0
        }) +> check
        val obs = dsl.observer.watch({
          postCheckAttempts += 1
          if (postCheckAttempts >= 2) items = List(1, 2, 3)
          items
        })
        val plan = Plan.action(action)
        val test = plan.withObserver(obs).withoutState
          .withRetryPolicy(Retry.Policy.fixedIntervalAndAttempts(Duration.Zero, 2))
        val report = test.withoutRef.run()
        report.assert()
      }

      "elemChangesMutable" - {
        val buf = scala.collection.mutable.ArrayBuffer(1, 2)
        val dsl = Dsl[Unit, Unit, Unit]
        val check = dsl.focus("Items")
          .collection(_ => buf)
          .map(_ * 2)
          .assert.elemChanges()(add = 6)
        val action = dsl.action("mutate")(_ => buf += 3) +> check
        val report = Plan.action(action).withoutObserver.withoutState.withoutRef.run()
        report.assert()
      }

      "elemChangesByUsesAfterForName" - {
        var items = List(1, 2)
        val dsl = Dsl[Unit, List[Int], (List[Int], List[Int])]
        val check = dsl.focus("Items")
          .collection(_.obs)
          .assert.elemChangesBy(_.state._1, _.state._2)
        val action = dsl.action("replace 1 with 3")(_ => items = List(2, 3))
          .updateState(_ => (List(1), List(3))) +> check
        val report = Plan.action(action)
          .withObserver(dsl.observer.watch(items))
          .withInitialState((Nil, Nil))
          .withoutRef
          .run()
        report.assert()
        val text = report.format(Report.Format.Default.uncolouredAscii.alwaysShowChildren)
        assertContains(text, "Items should change: -1 +3.")
      }
    }

    "increaseBy" - {
      val dsl = Dsl[Unit, Int, Unit]
      val focus = dsl.focus("Counter").value(_.obs)
      val fmt = Report.Format.Default.uncolouredAscii.alwaysShowChildren

      "pass" - {
        var x = 7
        val a = dsl.action("act")(_ => x = 9) +> focus.assert.increaseBy(2)
        Plan.action(a).withObserver(dsl.observer.watch(x)).withoutState.withoutRef.run().assert()
      }

      "failDifferent" - {
        var x = 7
        val a = dsl.action("act")(_ => x = 8) +> focus.assert.increaseBy(2)
        val r = Plan.action(a).withObserver(dsl.observer.watch(x)).withoutState.withoutRef.run()
        val text = r.format(fmt)
        assertContains(text, "Got 8, expected 7 to change into 9.")
      }

      "failUnchanged" - {
        val x = 7
        val a = dsl.action("act")(_ => ()) +> focus.assert.increaseBy(2)
        val r = Plan.action(a).withObserver(dsl.observer.watch(x)).withoutState.withoutRef.run()
        val text = r.format(fmt)
        assertContains(text, "Expected 7 to change, but it didn't.")
      }

      "negPass" - {
        var x = 7
        val a = dsl.action("act")(_ => x = 8) +> focus.assert.not.increaseBy(2)
        Plan.action(a).withObserver(dsl.observer.watch(x)).withoutState.withoutRef.run().assert()
      }

      "negFail" - {
        var x = 7
        val a = dsl.action("act")(_ => x = 9) +> focus.assert.not.increaseBy(2)
        val r = Plan.action(a).withObserver(dsl.observer.watch(x)).withoutState.withoutRef.run()
        val text = r.format(fmt)
        assertContains(text, "Counter shouldn't increase by 2. -- 7 changed into 9.")
      }
    }

    "decreaseBy" - {
      val dsl = Dsl[Unit, Int, Unit]
      val focus = dsl.focus("Counter").value(_.obs)
      val fmt = Report.Format.Default.uncolouredAscii.alwaysShowChildren

      "pass" - {
        var x = 7
        val a = dsl.action("act")(_ => x = 5) +> focus.assert.decreaseBy(2)
        Plan.action(a).withObserver(dsl.observer.watch(x)).withoutState.withoutRef.run().assert()
      }

      "failDifferent" - {
        var x = 7
        val a = dsl.action("act")(_ => x = 6) +> focus.assert.decreaseBy(2)
        val r = Plan.action(a).withObserver(dsl.observer.watch(x)).withoutState.withoutRef.run()
        val text = r.format(fmt)
        assertContains(text, "Got 6, expected 7 to change into 5.")
      }

      "failUnchanged" - {
        val x = 7
        val a = dsl.action("act")(_ => ()) +> focus.assert.decreaseBy(2)
        val r = Plan.action(a).withObserver(dsl.observer.watch(x)).withoutState.withoutRef.run()
        val text = r.format(fmt)
        assertContains(text, "Expected 7 to change, but it didn't.")
      }
    }

    "increment" - {
      val dsl = Dsl[Unit, Int, Unit]
      val focus = dsl.focus("Counter").value(_.obs)
      val fmt = Report.Format.Default.uncolouredAscii.alwaysShowChildren

      "pass" - {
        var x = 7
        val a = dsl.action("act")(_ => x = 8) +> focus.assert.increment
        Plan.action(a).withObserver(dsl.observer.watch(x)).withoutState.withoutRef.run().assert()
      }

      "failDifferent" - {
        var x = 7
        val a = dsl.action("act")(_ => x = 10) +> focus.assert.increment
        val r = Plan.action(a).withObserver(dsl.observer.watch(x)).withoutState.withoutRef.run()
        val text = r.format(fmt)
        assertContains(text, "Got 10, expected 7 to change into 8.")
      }
    }

    "decrement" - {
      val dsl = Dsl[Unit, Int, Unit]
      val focus = dsl.focus("Counter").value(_.obs)
      val fmt = Report.Format.Default.uncolouredAscii.alwaysShowChildren

      "pass" - {
        var x = 7
        val a = dsl.action("act")(_ => x = 6) +> focus.assert.decrement
        Plan.action(a).withObserver(dsl.observer.watch(x)).withoutState.withoutRef.run().assert()
      }

      "failDifferent" - {
        var x = 7
        val a = dsl.action("act")(_ => x = 10) +> focus.assert.decrement
        val r = Plan.action(a).withObserver(dsl.observer.watch(x)).withoutState.withoutRef.run()
        val text = r.format(fmt)
        assertContains(text, "Got 10, expected 7 to change into 6.")
      }
    }

    "nameUtils" - {
      import teststate.dsl.NameUtils

      "collChangeFn" - {
        val fn = NameUtils.collChangeFn[Unit, Int]("Items", true, "change", _ => List(1), _ => List(2))
        val name = fn(Some(BeforeAfter((), ())))
        assertEq(name.value, "Items should change: -1 +2.")
        assertEq(name.value, "Items should change: -1 +2.")
      }

      "collChangeFnUsesAfter" - {
        val fn = NameUtils.collChangeFn[Int, Int]("Items", true, "change", i => List(i), i => List(i * 10))
        val name = fn(Some(BeforeAfter(before = 1, after = 2)))
        assertEq(name.value, "Items should change: -2 +20.")
      }

      "subjectShouldVerbLaziness" - {
        var evaluated = false
        def focusName = { evaluated = true; "Items" }
        val name = NameUtils.subjectShouldVerb(focusName, true, "verb")
        assert(!evaluated)
        assertEq(name.value, "Items should verb.")
        assert(evaluated)
      }

      "equalLaziness" - {
        var evaluated = false
        def focusName = { evaluated = true; "Items" }
        val name = NameUtils.equal(focusName, true, 3)
        assert(!evaluated)
        assertEq(name.value, "Items should be 3.")
        assert(evaluated)
      }

      "equalFnLaziness" - {
        var evaluated = false
        def focusName = { evaluated = true; "Items" }
        val fn = NameUtils.equalFn[Unit, Int](focusName, true, _ => 3)
        assert(!evaluated)
        assertEq(fn(None).value, "Items should be <?>.")
        assert(evaluated)
      }

      "equalMultiline" - {
        val name = NameUtils.equal("Data", true, "line1\nline2")
        assertEq(name.value, "Data should be:\n  line1\n  line2")
      }
    }

    "chooseAttemptContextualName" - {
      val d = Dsl[Unit, Int, Int]
      val fmt = Report.Format.Default.uncolouredAscii.alwaysShowChildren
      val actionName: d.ActionName = NameFn(_.fold("Fail <?>")(i => s"Fail obs=${i.obs} state=${i.state}"))
      val osName: d.AssertionName = NameFn(_.fold("Check <?>")(i => s"Check obs=${i.obs} state=${i.state}"))

      def run(plan: d.Plan): Report[String] =
        plan.withObserver(d.observer.watch(42)).withInitialState(99).withoutRef.run()

      "fail" - {
        val r = run(Plan.action(d.fail(actionName)("err")))
        val text = r.format(fmt)
        assert(r.failed)
        assertContains(text, "Fail obs=42 state=99")
        assertNotContains(text, "Fail <?>")
      }

      "chooseActionAttempt" - {
        val r = run(Plan.action(d.chooseActionAttempt(actionName)(_ => Left("err"))))
        val text = r.format(fmt)
        assert(r.failed)
        assertContains(text, "Fail obs=42 state=99")
        assertNotContains(text, "Fail <?>")
      }

      "chooseInvariantAttempt" - {
        val inv = d.chooseInvariantAttempt(osName)(_ => Left("err"))
        val r = run(Plan(d.action("act")(_ => ()), inv))
        val text = r.format(fmt)
        assert(r.failed)
        assertContains(text, "Check obs=42 state=99")
        assertNotContains(text, "Check <?>")
      }

      "choosePointAttempt" - {
        val act = d.action("act")(_ => ()) +> d.choosePointAttempt(osName)(_ => Left("err"))
        val r = run(Plan.action(act))
        val text = r.format(fmt)
        assert(r.failed)
        assertContains(text, "Check obs=42 state=99")
        assertNotContains(text, "Check <?>")
      }

      "chooseAroundAttempt" - {
        val act = d.action("act")(_ => ()) +> d.chooseAroundAttempt(osName)(_ => Left("err"))
        val r = run(Plan.action(act))
        val text = r.format(fmt)
        assert(r.failed)
        assertContains(text, "Check obs=42 state=99")
        assertNotContains(text, "Check <?>")
      }

      "fallbackWhenContextualNameThrows" - {
        val throwingName: d.ActionName = NameFn(_.fold("Fallback")(_ => sys.error("boom")))
        val r = run(Plan.action(d.chooseActionAttempt(throwingName)(_ => Left("err"))))
        val text = r.format(fmt)
        assert(r.failed)
        assertContains(text, "Fallback")
        assertContains(text, "err")
      }
    }

    "expectNotEqual" - {
      val d = Dsl[Unit, Int, Unit]
      val focus = d.focus("Counter").value(_.obs)
      val fmt = Report.Format.Default.uncolouredAscii.alwaysShowChildren

      "notEqual" - {
        val r = Plan.action(d.emptyAction +> focus.assert.not.equal(5))
          .withObserver(d.observer.watch(5)).withoutState.withoutRef.run()
        val text = r.format(fmt)
        assert(r.failed)
        assertContains(text, "Counter shouldn't be 5. -- Got 5.")
      }

      "notChangeTo" - {
        var x = 7
        val a = d.action("act")(_ => x = 9) +> focus.assert.not.changeTo(_ + 2)
        val r = Plan.action(a).withObserver(d.observer.watch(x)).withoutState.withoutRef.run()
        val text = r.format(fmt)
        assert(r.failed)
        assertContains(text, "Counter shouldn't be 9. -- Got 9.")
      }

      "notDecreaseBy" - {
        var x = 7
        val a = d.action("act")(_ => x = 5) +> focus.assert.not.decreaseBy(2)
        val r = Plan.action(a).withObserver(d.observer.watch(x)).withoutState.withoutRef.run()
        val text = r.format(fmt)
        assert(r.failed)
        assertContains(text, "Counter shouldn't decrease by 2. -- 7 changed into 5.")
      }

      "notIncreaseByZero" - {
        val x = 7
        val a = d.action("act")(_ => ()) +> focus.assert.not.increaseBy(0)
        val r = Plan.action(a).withObserver(d.observer.watch(x)).withoutState.withoutRef.run()
        val text = r.format(fmt)
        assert(r.failed)
        assertContains(text, "Counter shouldn't increase by 0. -- Expected 7 to change, but it didn't.")
      }

      "changeStillUsesExpectedToChange" - {
        val x = 7
        val a = d.action("act")(_ => ()) +> focus.assert.change
        val r = Plan.action(a).withObserver(d.observer.watch(x)).withoutState.withoutRef.run()
        val text = r.format(fmt)
        assert(r.failed)
        assertContains(text, "Counter should change. -- Expected 7 to change, but it didn't.")
      }

      "noChange" - {
        var x = 7
        val a = d.action("act")(_ => x = 8) +> focus.assert.noChange
        val r = Plan.action(a).withObserver(d.observer.watch(x)).withoutState.withoutRef.run()
        val text = r.format(fmt)
        assert(r.failed)
        assertContains(text, "Counter shouldn't change. -- 7 changed into 8.")
      }
    }

  }
}

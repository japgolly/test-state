package teststate

import cats.instances.int._
import cats.instances.string._
import cats.instances.vector._
import japgolly.microlibs.testutil.TestUtil._
import nyaya.gen.Gen
import nyaya.test.Settings
import teststate.Exports._
import teststate.NyayaSupport._
import utest._

object NyayaSupportTest extends TestSuite {

  override def tests = Tests {

    "genActionsByObservesUpdatedStateAndObsPerStep" - {
      var ref = 0
      var seenStates = Vector.empty[Int]
      var seenObs = Vector.empty[Int]

      val dsl = Dsl[Unit, Int, Int]
      implicit val settings: Settings = Settings().setSampleSize(4)

      val actions = dsl.genActionsBy("gen") { ros =>
        seenStates :+= ros.state
        seenObs :+= ros.obs
        Gen.pure(dsl.action(s"inc from ${ros.state}")(_ => ref += 1).updateState(_ + 1))
      }

      val report = Plan.action(actions).withObserver(dsl.observer.watch(ref)).withInitialState(0).withoutRef.run()
      report.assert()
      assertEq(ref, 4)
      assertEq(seenStates, Vector(0, 1, 2, 3))
      assertEq(seenObs, Vector(0, 1, 2, 3))
    }

    "genActionsRunsSampleSizeTimes" - {
      var ref = 0
      val dsl = Dsl[Unit, Int, Int]
      implicit val settings: Settings = Settings().setSampleSize(3)

      val actions = dsl.genActions("gen")(Gen.pure(dsl.action("inc")(_ => ref += 1).updateState(_ + 1)))

      val report = Plan.action(actions).withObserver(dsl.observer.watch(ref)).withInitialState(0).withoutRef.run()
      report.assert()
      assertEq(ref, 3)
    }

    "genActionsRespectsSeed" - {
      val dsl = Dsl[Unit, Unit, Unit]

      def runWithSeed(seed: Long): Vector[Int] = {
        var seen = Vector.empty[Int]
        implicit val settings: Settings = Settings().setSampleSize(10).setSeed(seed)
        val actions = dsl.genActions("gen")(Gen.int.map(n => dsl.action(s"n=$n")(_ => seen :+= n)))
        Plan.action(actions).withoutObserver.withoutState.withoutRef.run().assert()
        seen
      }

      val a = runWithSeed(12345L)
      val b = runWithSeed(12345L)
      val c = runWithSeed(67890L)
      assertEq(a.size, 10)
      assertEq(a, b)
      assert(a != c)
    }

    "genActionsByRespectsSeed" - {
      val dsl = Dsl[Unit, Unit, Unit]

      def mkActions(seed: Long, record: Int => Unit) = {
        implicit val settings: Settings = Settings().setSampleSize(10).setSeed(seed)
        dsl.genActionsBy("gen")(_ => Gen.int.map(n => dsl.action(s"n=$n")(_ => record(n))))
      }

      var seenA = Vector.empty[Int]
      val actionsA = mkActions(12345L, seenA :+= _)
      Plan.action(actionsA).withoutObserver.withoutState.withoutRef.run().assert()

      // Re-running the same Actions instance is also deterministic
      val firstRun = seenA
      seenA = Vector.empty
      Plan.action(actionsA).withoutObserver.withoutState.withoutRef.run().assert()
      val repeatRun = seenA

      var seenB = Vector.empty[Int]
      Plan.action(mkActions(12345L, seenB :+= _)).withoutObserver.withoutState.withoutRef.run().assert()

      var seenC = Vector.empty[Int]
      Plan.action(mkActions(67890L, seenC :+= _)).withoutObserver.withoutState.withoutRef.run().assert()

      assertEq(firstRun.size, 10)
      assertEq(firstRun, repeatRun)
      assertEq(firstRun, seenB)
      assert(firstRun != seenC)
    }

    "genActionsByCoProductNameIncludesIndex" - {
      val dsl = Dsl[Unit, Unit, Unit]
      implicit val settings: Settings = Settings().setSampleSize(3)
      val actions = dsl.genActionsBy("gen")(_ => throw new RuntimeException("boom"))

      val tree = actions.nameTree
      val childNames = tree.elements.head.children.elements.map(_.value)
      assertEq(childNames, Vector("[1/3] gen", "[2/3] gen", "[3/3] gen"))

      val report = Plan.action(actions).withoutObserver.withoutState.withoutRef.run()
      val text = report.format(Report.Format.Default.uncolouredAscii.alwaysShowChildren)
      assertContains(text, "[1/3] gen")
      assertContains(text, "[2/3] gen")
      assertContains(text, "[3/3] gen")
    }

  }
}

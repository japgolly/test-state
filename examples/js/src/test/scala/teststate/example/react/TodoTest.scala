package teststate.example.react

import japgolly.scalajs.react.test._
import teststate.example.react.TestState._
import teststate.example.react.TodoTestDsl._
import utest._

object TodoTest extends TestSuite {

  /**
   * Here be all the invariants for the TodoComponent.
   *
   * They be validated before and after each action executes, arr.
   */
  val invariants: dsl.Invariants = {

    // Invariant #1
    val totalEqualsCompletePlusPending =
      dsl.focus("Total and (complete + pending) in summary")
        .compare(_.obs.summaryTotal, i => i.obs.summaryComplete + i.obs.summaryPending)
        .assert.equal

    // Invariant #2
    val itemCountEqualsTotal   = itemCount.assert.equalBy(_.obs.summaryTotal)
    val itemCountEqualsPending = itemCount.assert.equalBy(_.obs.summaryPending)
    val expectedVisibleItems =
      dsl.chooseInvariant("Expected visible items")(_.obs.showingComplete match {
        case true  => itemCountEqualsTotal
        case false => itemCountEqualsPending
      })

    // Invariant #3
    val numberOfCompleteButtonsEqualsPending =
      dsl.focus("Number of 'Complete' buttons")
        .compare(_.obs.completeItemButtonCount, _.obs.summaryPending)
        .assert.equal

    // Invariant #4
    val addButtonTextIsBlank =
      dsl.test("'Add' button disabled = new-item text is blank.")(i =>
        i.obs.newItemText.trim.isEmpty == i.obs.newItemButtonDisabled)

    // Ensure observation always matches expected state
    //
    // (The only reason this doesn't start with "invars &= " like the invariants above, is simply to demonstrate that
    // invariants are just normal immutable Scala values. You can compose with & whenever and however you like).
    //
    val expectedStateIsCorrect =
      dsl.focus("Total items"    ).obsAndState(_.summaryTotal   , _.total    ).assert.equal &
      dsl.focus("Completed items").obsAndState(_.summaryComplete, _.completed).assert.equal

    totalEqualsCompletePlusPending &
      expectedVisibleItems &
      numberOfCompleteButtonsEqualsPending &
      addButtonTextIsBlank &
      expectedStateIsCorrect
  }

  // ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

  def runTest(plan: dsl.Plan): Report[String] =
    ReactTestUtils.withRenderedIntoDocument(TodoComponent.Component()) { c =>

      def observe() = new TodoObs(c.domZipper)

      val test = plan
        .addInvariants(invariants)
        .withInitialState(State(0, 0))
        .withObserver(dsl.observer watch observe())

      test.withoutRef.run()
    }

  // ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

  override def tests = Tests {

    val plan = Plan.action(
      addItem("hello")

      >> addItem("hello2")

      >> addItem(" blah 3 ")
      +> visibleItemNames.assert.contains("blah 3")

      >> completeItem("hello2")
      +> visibleItemNames.size.assert.decrement

      >> toggleShowCompleted
      +> showingComplete.assert.change
      +> visibleItemNames.size.assert.increment

      >> toggleShowCompleted
      +> showingComplete.assert.change
      +> visibleItemNames.assert("hello", "blah 3")

      >> completeItem("blah 3")
      +> visibleItemNames.assert("hello")
    )

    runTest(plan).assert()
  }
}

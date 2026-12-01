package teststate.example.selenium.todo

import scala.concurrent.duration._
import teststate.example.selenium.TestState._
import teststate.example.selenium.todo.TodoTestDsl._
import utest._

object SeleniumTodoTest extends TestSuite {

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

    // Invariants #5 and #6: Ensure observation always matches expected state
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

  def runTest(plan: dsl.Plan): Report[String] = {

    val observer = dsl.observer { driver =>
      val $ = FastDomZipperSelenium.html(driver).apply("section.demo")
      $.ensureConsistency(new TodoObs(_))
    }

    val driver = newChrome()
    try {
      driver.get("https://japgolly.github.io/scalajs-react/#examples/todo-2")
      plan
        .addInvariants(invariants)
        .withInitialState(State(0, 0))
        .withObserver(observer)
        .withRef(driver)
        .withRetryPolicy(Retry.Policy.fixedIntervalWithTimeout(100 millis, 10 seconds))
        .run()
    } finally
      driver.quit()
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

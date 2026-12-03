package teststate.example.selenium.todo_parallel

import monocle.macros.GenLens
import org.openqa.selenium.WebDriver
import teststate.example.selenium.TestState._

object TodoTestDsl {

  case class Ref(tab: Tab[WebDriver]) {
    def observe(): TodoObs =
      tab.use(webDriver =>                    // Ensure we're on our allocated tab
        FastDomZipperSelenium
          .html(webDriver)                    // Create a DomZipper starting at the <html> tag
          .apply("section.demo")              // Scope DOM zipper down to the demo section of the page
          .ensureConsistency(new TodoObs(_))) // Ensure page doesn't change mid-observation

  }

  /**
   * This is some (expected) state we will maintain ourselves as actions are performed.
   *
   * It is used to make ensure that observations about the real state (via [[TodoObs]]) are what we expect.
   */
  case class State(total: Int, completed: Int)

  object State {
    val total = GenLens[State](_.total)
    val completed = GenLens[State](_.completed)
  }

  val dsl = Dsl[Ref, TodoObs, State]
    .withSeleniumTab(_.tab)

  val showingComplete  = dsl.focus("ShowingComplete"   ).value(_.obs.showingComplete)
  val itemCount        = dsl.focus("Visible item count").value(_.obs.visibleItemCount)
  val visibleItemNames = dsl.focus("Visible item names").collection(_.obs.itemCompleteButtons.keys)

  def setNewText(text: String): dsl.Actions =
    dsl.action(s"Set new text to '$text'")(_.obs.newItemInput.dom().clearAndSendKeys(text))

  val clickAdd: dsl.Actions =
    dsl.action("Click the 'Add' button")(_.obs.newItemButton.dom().click())

  def addItem(text: String): dsl.Actions =
    ( setNewText(text)
      +> dsl.test("Add button must be enabled.")(!_.obs.newItemButtonDisabled)
      >> clickAdd.updateState(State.total.modify(_ + 1))
      +> dsl.focus("New item text").value(_.obs.newItemText).assert("")
    ).group(s"Add item: '$text'")

  def completeItem(name: String): dsl.Actions =
    dsl.action("Complete item: " + name).attempt(_.obs.itemCompleteButtons.get(name) match {
      case None            => Some("Item not found.")
      case Some(None)      => Some("Item missing 'Complete' button.")
      case Some(Some(dom)) => dom().click(); None
    })
      .updateState(State.completed.modify(_ + 1))

  val toggleShowCompleted: dsl.Actions =
    dsl.action("Toggle ShowCompleted")(_.obs.showCompleteInput.dom().click())

  // ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

  /**
   * Here be all the invariants.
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
}

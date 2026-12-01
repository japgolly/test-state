package teststate.example.react

import japgolly.scalajs.react.test._
import monocle.macros.GenLens
import teststate.example.react.TestState._

object TodoTestDsl {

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

  val dsl = Dsl[Unit, TodoObs, State]

  val showingComplete  = dsl.focus("ShowingComplete"   ).value(_.obs.showingComplete)
  val itemCount        = dsl.focus("Visible item count").value(_.obs.visibleItemCount)
  val visibleItemNames = dsl.focus("Visible item names").collection(_.obs.itemCompleteButtons.keys)

  def setNewText(text: String): dsl.Actions =
    dsl.action(s"Set new text to '$text'")(SimEvent.Change(text) simulate _.obs.newItemInput)

  val clickAdd: dsl.Actions =
    dsl.action("Click the 'Add' button")(Simulate click _.obs.newItemButton)

  def addItem(text: String): dsl.Actions =
    ( setNewText(text)
      +> dsl.test("Add button must be enabled.")(!_.obs.newItemButtonDisabled)
      >> clickAdd.updateState(State.total.modify(_ + 1))
      +> dsl.focus("New item text").value(_.obs.newItemText).assert("")
    ).group(s"Add item: '$text'")

  def completeItem(name: String): dsl.Actions =
    dsl.action("Complete item: " + name).attempt(_.obs.itemCompleteButtons.get(name) match {
      case None          => Some("Item not found.")
      case Some(None)    => Some("Item missing 'Complete' button.")
      case Some(Some(b)) => Simulate click b; None
    })
    .updateState(State.completed.modify(_ + 1))

  val toggleShowCompleted: dsl.Actions =
    dsl.action("Toggle ShowCompleted")(Simulate change _.obs.showCompleteInput) +>
      showingComplete.assert.change
}

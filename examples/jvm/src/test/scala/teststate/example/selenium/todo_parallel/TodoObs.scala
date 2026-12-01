package teststate.example.selenium.todo_parallel

import teststate.example.selenium.TestState._

/**
 * Observation capturing everything we want to know about the Todo component.
 *
 * This becomes the stateless snapshot of the component's DOM / what a user would see.
 */
final class TodoObs($: FastDomZipperSelenium) {

  val showCompleteInput =
    $("label input")

  val showingComplete: Boolean =
    showCompleteInput.checked

  private val newForm = $("div > input").parent
  val newItemInput    = newForm("input")
  val newItemButton   = newForm("button")

  val newItemText: String =
    newItemInput.value

  val newItemButtonDisabled: Boolean =
    newItemButton.disabled

  private val items =
    $.collect0n("li")

  val itemCompleteButtons =
    items.map(z => z("pre").innerText -> z.collect01("button").doms).toMap

  val visibleItemCount: Int =
    items.size

  val completeItemButtonCount: Int =
    itemCompleteButtons.valuesIterator.count(_.nonEmpty)

  // There is only one <table>
  private val summaryTable = $("table")

  // Find the row first, then get its 2nd <td>
  private def summaryInt(name: String): Int =
    summaryTable
      .collect1n("tr")
      .filter(_.innerText.contains(name))
      .singleton
      .apply("td", 2 of 2)
      .innerText
      .toInt

  val summaryTotal    = summaryInt("Total")
  val summaryComplete = summaryInt("Complete")
  val summaryPending  = summaryInt("Pending")
}

package teststate.example.react

import org.scalajs.dom.html
import teststate.example.react.TestState._

/**
 * Observation capturing everything we want to know about the Todo component.
 *
 * This becomes the stateless snapshot of the component's DOM / what a user would see.
 */
final class TodoObs($: DomZipperJs) {

  val showCompleteInput =
    $("label:contains('Show') input").domAsInput

  val showingComplete: Boolean =
    showCompleteInput.checked

  private val newForm = $("*[data-new-form]")

  val newItemInput  = newForm("input" ).domAsInput
  val newItemButton = newForm("button").domAsButton

  val newItemText: String =
    newItemInput.value

  val newItemButtonDisabled: Boolean =
    newItemButton.disabled

  private val items =
    $.collect0n("li")

  val itemCompleteButtons: Map[String, Option[html.Button]] =
    items.map(z =>
      z("pre").innerText -> z.collect01("button").domsAsButton
    ).toMap

  val visibleItemCount: Int =
    items.size

  val completeItemButtonCount: Int =
    itemCompleteButtons.valuesIterator.count(_.isDefined)

  // There is only one <table>
  private val summaryTable = $("table")

  // Find the row first, then get its 2nd <td>
  private def summaryInt(name: String): Int =
    summaryTable("tr", _.innerText.contains(name))("td", 2 of 2).innerText.toInt

  val summaryTotal    = summaryInt("Total")
  val summaryComplete = summaryInt("Complete")
  val summaryPending  = summaryInt("Pending")
}

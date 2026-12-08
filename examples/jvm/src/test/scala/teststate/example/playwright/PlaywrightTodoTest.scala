package teststate.example.playwright

import com.microsoft.playwright._
import scala.concurrent.duration._
import teststate.example.playwright.TestState._
import teststate.example.playwright.TodoTestDsl._
import utest._

object PlaywrightTodoTest extends TestSuite {

  def runTest(plan: dsl.Plan): Report[String] = {
    val observer = dsl.observer { page =>
      val $ = DomZipperPlaywright.html(page).apply("section.demo")
      $.ensureConsistency(new TodoObs(_))
    }

    val playwright = Playwright.create()
    try {
      val browser = playwright.chromium().launch()
      val page = browser.newPage()
      page.navigate("https://japgolly.github.io/scalajs-react/#examples/todo-2")
      page.setDefaultTimeout(10000) // timeout after 10s instead of the default 30s
      plan
        .addInvariants(invariants)
        .withInitialState(State(0, 0))
        .withObserver(observer)
        .withRef(page)
        .withRetryPolicy(Retry.Policy.fixedIntervalWithTimeout(20 millis, 10 seconds))
        .withLogging
        .run()
    } finally {
      playwright.close()
      println()
    }
  }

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

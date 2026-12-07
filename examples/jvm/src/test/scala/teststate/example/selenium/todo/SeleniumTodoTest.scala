package teststate.example.selenium.todo

import scala.concurrent.duration._
import teststate.example.selenium.TestState._
import teststate.example.selenium.todo.TodoTestDsl._
import utest._

object SeleniumTodoTest extends TestSuite {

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
        .withObserver(observer.logAfter) // add logging
        .withRef(driver)
        .withRetryPolicy(Retry.Policy.fixedIntervalWithTimeout(20 millis, 10 seconds))
        .withCallbacks(dsl.callbacks.aroundActions.logAfter) // add logging
        .run()
    } finally {
      driver.quit()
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

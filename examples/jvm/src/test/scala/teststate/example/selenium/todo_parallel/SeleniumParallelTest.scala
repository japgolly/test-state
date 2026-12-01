package teststate.example.selenium.todo_parallel

import java.util.concurrent.Executors
import scala.concurrent.duration._
import scala.concurrent.ExecutionContext
import scala.concurrent.Future
import scala.concurrent.Await
import teststate.example.selenium.TestState._
import teststate.example.selenium.todo_parallel.TodoTestDsl._
import utest._

object SeleniumParallelTest extends TestSuite {

  private val test1 = Plan.action(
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

  private val test2 = Plan.action(
    addItem("hello")
    >> addItem("hello2")
    >> completeItem("hello")
    >> completeItem("hello2")
    >> toggleShowCompleted +> showingComplete.assert.change
    >> toggleShowCompleted +> showingComplete.assert.change
  )

  private val test3 = Plan.action(
    toggleShowCompleted
    >> addItem("hello")
    >> toggleShowCompleted
    >> addItem("hello2")
    >> toggleShowCompleted
    >> completeItem("hello")
    >> completeItem("hello2")
  )

  private def makeTest(plan: dsl.Plan) =
    plan
      .addInvariants(invariants)
      .withInitialState(State(0, 0))
      .withObserver(dsl.observer(_.observe()))
      .withRetryPolicy(Retry.Policy.fixedIntervalWithTimeout(100 millis, 10 seconds))

  private def runAllTestsInParallel(): Unit = {
    implicit val ec    = ExecutionContext.fromExecutorService(Executors.newFixedThreadPool(3))
    val url            = "https://japgolly.github.io/scalajs-react/#examples/todo-2"
    val mb             = MultiBrowser(newChrome(), GrowthStrategy.maxBrowsers(1))
    try {
      val testPlans    = List(test1, test2, test3)
      val tests        = testPlans.map(makeTest(_).withLazyRef(Ref(mb.openTabTo(url))))
      val testsAsync   = tests.map(_.trans(ExecutionModel.toFuture))
      val asyncResults = Future.traverse(testsAsync)(_.run())
      val results      = Await.result(asyncResults, 1 minute)
      results.foreach(_.assert())
    } finally {
      mb.close()
      ec.shutdown()
    }
  }

  override def tests = Tests {
    runAllTestsInParallel()
  }
}

package teststate.benchmark

import teststate.example.selenium.TestState._
import teststate.example.selenium.todo.SeleniumTodoTest
import teststate.example.selenium.todo.TodoTestDsl._

object BenchmarkSelenium {

  def apply(steps: Int): Unit = {
    def step(n: Int): dsl.Actions = {
      val name = s"item-$n"
      addItem(name) >> completeItem(name) >> toggleShowCompleted >> toggleShowCompleted
    }

    val plan =
      Plan.action(
        Vector.tabulate(steps)(step).reduce(_ >> _)
          .group(s"$steps steps"))

    SeleniumTodoTest.runTest(plan).assert()
  }
}

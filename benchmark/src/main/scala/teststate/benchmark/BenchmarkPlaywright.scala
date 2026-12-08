package teststate.benchmark

import teststate.example.playwright.PlaywrightTodoTest
import teststate.example.playwright.TestState._
import teststate.example.playwright.TodoTestDsl._

object BenchmarkPlaywright {

  def apply(steps: Int): Unit = {
    def step(n: Int): dsl.Actions = {
      val name = s"item-$n"
      addItem(name) >> completeItem(name) >> toggleShowCompleted >> toggleShowCompleted
    }

    val plan =
      Plan.action(
        Vector.tabulate(steps)(step).reduce(_ >> _)
          .group(s"$steps steps"))

    PlaywrightTodoTest.runTest(plan).assert()
  }
}

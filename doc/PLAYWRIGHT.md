# Test Automation using Playwright

- [Tutorial](#tutorial)
- [Tips](#tips)
- [Running tests in parallel](#running-tests-in-parallel)

## Tutorial

A tutorial for writing tests with Playwright is
[available here](https://japgolly.github.io/blog/posts/2026/testing-webapps/).

## Tips

* Use consistency checks.

  Consistency checks ensure that the page hasn't changed since the check was created.
  This is useful to ensure that both the page doesn't change mid-observation,
  and the page hasn't changed by the time the next action is scheduled.

  There are two ways of doing this.
  The first way: call `ensureConsistency` around your observation in your observer:

  ```scala
  val observer = dsl.observer { driver =>
    val $ = DomZipperPlaywright.html(driver)
    $.ensureConsistency(new Obs(_))
  }
  ```

  The second way: call `startConsistencyCheck` from within your observation class,
  and then check consistency at the end.

  ```scala
  class Obs($: DomZipperPlaywright) {
    // Before making any observations...
    val checkConsistency = $.startConsistencyCheck()

    // ... obs here ...

    // After making all observations, ensure the page didn't change mid-observation
    checkConsistency()
  }

  val dsl = Dsl[Ref, Obs, Unit]
    .withPreActionAssertion(_.obs.checkConsistency()) // Ensure the page hasn't changed by action time
  ```

* Order your largest tests first.

  If you're running lots of tests in parallel,
  you can reduce the total test time by scheduling the largest tests to run first.

  It's quite easy to programmatically approximate test size: simply call `.nameTree.deepSize` on your plan.

## Running tests in parallel

Playwright is designed to be used in a single-threaded manner.
For parallel testing, create a new `Playwright` instance per thread.
See the tutorial linked above for more info.

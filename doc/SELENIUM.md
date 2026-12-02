# Test Automation using Selenium

- [Tips](#tips)
- [Running tests in parallel](#running-tests-in-parallel)
- [Extension methods](#extension-methods)

## Tips

These tips will help you get the most of test-state and Selenium.

* Never use `Thread.sleep`. Instead use a retry policy and just write your observations and actions
  as if `Thread.sleep` were already in all of the right places.

  ```scala
  // Example of how to set a retry policy
  plan
    .test(observer)
    .stateless
    .withRef(driver)
    .withRetryPolicy(Retry.Policy.fixedIntervalWithTimeout(100 millis, 20 seconds)) // **** HERE ****
    .run()
  ```

* Use `FastDomZipperSelenium` instead of `DomZipperSelenium` for speed-ups in the range of 5-50x.
  It works by combining two DomZippers -- a Selenium one, and a [Jsoup](https://jsoup.org) one --
  such that nearly all observations are performed in-memory, and dom lookups are verified in-memory
  during observation but only acquired on-demand as needed by actions.

* It's a good idea to disable CSS animations, transformations and transitions.
  There is an extension method on `WebDriver` called `.disableCssAnimation()` to do this.
  To use it, create an action that calls it and integrate it early in to your test plans.

  ```scala
  case class Ref(driver: WebDriver)

  val action = Dsl.action("Disable CSS animations")(_.ref.driver.disableCssAnimation())
  ```

  or if you're running in parallel:

  ```scala
  case class Ref(tab: Tab[WebDriver])

  val action = Dsl.action("Disable CSS animations")(_.ref.tab.use(_.disableCssAnimation()))
  ```

* Use consistency checks.

  Consistency checks ensure that the page hasn't changed since the check was created.
  This is useful to ensure that both the page doesn't change mid-observation,
  and the page hasn't changed by the time the next action is scheduled.

  There are two ways of doing this.
  The first way: call `ensureConsistency` around your observation in your observer:

  ```scala
  val observer = dsl.observer { driver =>
    val $ = FastDomZipperSelenium.html(driver)
    $.ensureConsistency(new Obs(_))
  }
  ```

  The second way: call `startConsistencyCheck` from within your observation class,
  and then check consistency at the end.

  ```scala
  class Obs($: FastDomZipperSelenium) {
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

test-state provides support for Selenium parallelism and concurrency.
The steps to follow are below.
(See [`SeleniumParallelTest.scala`](../examples/jvm/src/test/scala/teststate/example/selenium/todo_parallel/SeleniumParallelTest.scala) for an example.)

1. Add a `Tab[WebDriver]` to your ref. This will ensure that every test runs in its own dedicated tab.
   <br>**Don't** add a `WebDriver` to your ref — it will be provided via the tab.
1. Wrap your observation in `ref.tab.use` to get access to the `WebDriver`. For example:
    ```scala
    case class Ref(tab: Tab[WebDriver]) {
      def observe(): Obs =
        tab.use(webDriver =>                    // Ensure we're on our allocated tab
          FastDomZipperSelenium.html(webDriver) // Create a DomZipper starting at the <html> tag
            .ensureConsistency($ =>             // Ensure page doesn't change mid-observation
              new Obs($)))                      // Observe the page
    }
    ```
1. Add `.withSeleniumTab(_.tab)` to the end of your `Dsl` instance creation
1. Create an instance of `MultiBrowser`
1. If you need to perform per-browser setup, use `.onNewDriverWithTempTab` on your `MultiBrowser` instance
1. If you need to perform per-tab setup, use `.onNewTab` on your `MultiBrowser` instance
1. Ensure you call one of the following on your `MultiBrowser` instance:
    * `.close()`
    * `.closeRoot()`
    * `.onShutdownClose()`
    * `.onShutdownCloseRoot()`
1. Use `.withLazyRef(Ref(multiBrowser.openTabTo(url)))` when you're creating your test
1. Now run your tests in parallel and await all the results.
   An example of how to do so can be seen in [`SeleniumParallelTest.scala`](../examples/jvm/src/test/scala/teststate/example/selenium/todo_parallel/SeleniumParallelTest.scala):
  ```scala
  val tests        = List[dsl.RunnableTest](...)                 // List of tests
  val testsAsync   = tests.map(_.trans(ExecutionModel.toFuture)) // List of async tests
  val asyncResults = Future.traverse(testsAsync)(_.run())        // Future[List[Report[String]]]
  val results      = Await.result(asyncResults, 1 minute)        // List[Report[String]]
  multiBrowser.close()
  results.foreach(_.assert())
  ```

## Extension methods

The following extension methods are provided to `WebDriver` instances:

```scala
def addStyleTag(content: String): Unit
def disableCssAnimation(...): Unit
def executeJsOrThrow(cmd: String, args: AnyRef*): AnyRef
def onShutdownQuit(): Unit
def unsetOnBeforeUnload(): Unit
```

The following extension methods are provided to `WebElement` instances:

```scala
def children(): Vector[WebElement]
def classes(): Set[String]
def clearAndSendKeys(keys: String): Unit
def dragAndDrop(to: WebElement)(implicit d: WebDriver): Unit
def dragAndDropBy(offsetX: Int, offsetY: Int)(implicit d: WebDriver): Unit
def getValue(): Option[String]
def hoverMouseOver()(implicit d: WebDriver): Unit
def parent()(implicit d: WebDriver): WebElement
def scrollTo()(implicit d: WebDriver, s: ScrollLogic): Unit
def scrollToAndClick()(implicit d: WebDriver, s: ScrollLogic): Unit
def scrollToX()(implicit d: WebDriver, s: ScrollLogic): Unit
def scrollToY()(implicit d: WebDriver, s: ScrollLogic): Unit
def setValueTo(value: String): Unit
```

# Scala Test-State

Test **stateful** stuff **statelessly**, and reasonably.

# Contents

- [What is this?](#what-is-this)
- [How does this work?](#how-does-this-work)
- How do I use this?
  - [Usage](doc/USAGE.md)
  - [Types](doc/TYPES.md)
  - [DSL](doc/DSL.md)
  - [Composability](doc/COMPOSE.md)
  - [DOM Zippers](doc/DOM_ZIPPERS.md)
  - [Playwright](doc/PLAYWRIGHT.md)
  - [Selenium](doc/SELENIUM.md)
- [Modules](#modules)
- [Examples](#examples)
- [Changelogs](doc/changelog)
- [Support](#support)


# What is this?

See the blog post [Testing Moving Targets](https://japgolly.github.io/blog/posts/2026/testing-moving-targets/)
for a detailed explanation of what this library is.

Firstly, a quick mention of what this *is not*:

1. This is not a test *framework*.
   <br>Use it conjunction with ScalaTest, Specs2, μTest, etc.

1. This is not a property testing library.
   <br>Use it conjunction with ScalaCheck, Nyaya, ScalaProps, etc.

Ok, so what *is* this?
This is a library that:

1. Lets you write pure, immutable, referentially-transparent tests
   that verify stateful, effectful code or data.

1. Encourages composability of test concepts such as invariants/properties, pre/post conditions,
   dynamic actions/assertions, and more.

1. Makes test failure and inspection easy to comprehend.

### Uses

* Unit-test a webapp with Scala.JS.
* Integration testing.
* UAT automation.
* Random-test (fuzz-test) like Android's `monkeyrunner` or ScalaCheck's `Command` API.
* Data migration.


### Features

* Compiled for Scala & Scala.JS.
* Can run synchronously, asynchronously (`Future`) or in your own context-type (eg `IO`). Is stack-safe.
* Everything is immutable and composable.
* Everything can be transformed into (reused in) different contexts.
* Combines property and imperative testing.
* Actions and assertions can be non-deterministic and/or dependent on runtime state.
* Transparent and informative about test execution.
* Includes an abstract `DomZipper` which greatly simplifies the task of HTML/SVG observation.
* Comes with various `DomZipper` implementations and backends.
* Lots of platform-specific utilities for web testing.
* Configurable error handling. Be impure and throw exceptions or be pure and use a custom ADT to precisely maintain all forms of failure and error in your domain; it's up to you.
* Extension modules for various 3rd-party libraries. (Cats, more.)


# How does this work?

The key is to take **observations** of anything relevant in the stateful test subject.
Observations are like immutable snapshots.
They capture what the state was at a particular point in time.
Once an observation is captured, assertions are performed on it.

Optionally, you can specify some kind of test-only state that you modify as you test,
and use to ensure the real-world observations are what you expect.
<br>For example, if you're testing a bank account app, you could maintain your own expected balance such that
when you instruct the app to make a deposit, you add the same amount to your state.
You could then add an invariant that whenever the balance is shown in the app, it matches the expected state balance.

This is a (simplified) model of how tests are executed:

![concept](doc/concept.uml.png)

When retries are enabled, then test execution is
[like this](https://raw.githubusercontent.com/japgolly/test-state/main/doc/retries.gv.svg).

# How do I use this?
  - [Usage](doc/USAGE.md)
  - [Types](doc/TYPES.md)
  - [DSL](doc/DSL.md)
  - [Composability](doc/COMPOSE.md)
  - [DOM Zippers](doc/DOM_ZIPPERS.md)
  - [Playwright](doc/PLAYWRIGHT.md)
  - [Selenium](doc/SELENIUM.md)

# Modules

| Module                  | Description | JVM | JS |
|-------------------------|-------------|-----|-----|
| `core`                  | The core module. | JVM | JS |
| `dom-zipper`            | Standalone utility for observing web DOM with precision with conciseness.<br>This is the base API; concrete implementations below.<br>See [doc/DOM_ZIPPERS.md](doc/DOM_ZIPPERS.md). | JVM | JS |
| `dom-zipper-jsoup`      | DOM zipper built on [Jsoup](https://jsoup.org). | JVM | |
| `dom-zipper-playwright` | DOM zipper built on [Playwright](https://playwright.dev/java/). | JVM | |
| `dom-zipper-selenium`   | DOM zipper built on [Selenium](https://www.selenium.dev/).<br>Also comes with a fast version with uses Jsoup for nearly all operations which is 5-50x faster.<br>See [doc/SELENIUM.md](doc/SELENIUM.md). | JVM | |
| `dom-zipper-sizzle`     | DOM zipper built on [Sizzle](https://sizzlejs.com/). | | JS |
| `ext-cats`              | Extensions for [Cats](https://typelevel.org/cats/). | JVM | JS |
| `ext-cats-effect`       | Extensions for [Cats Effect](https://typelevel.org/cats-effect/). | JVM | JS |
| `ext-nyaya`             | Extensions for [Nyaya](https://github.com/japgolly/nyaya). | JVM | JS |
| `ext-scalajs-react`     | Extensions for [scalajs-react](https://github.com/japgolly/scalajs-react). | | JS |
| `ext-selenium`          | Extensions for [Selenium](https://www.selenium.dev/). | JVM | |
| `ext-zio`               | Extensions for [ZIO](https://zio.dev/). | JVM | JS |


# Examples

* [Playwright](./examples/jvm/src/test/scala/teststate/example/playwright/) - Demonstrates Playwright testing of external web content.
* [REST service](./examples/jvm/src/test/scala/teststate/example/rest/) - Demonstrates using Cats Effect, Tapir and sttp to test a REST service.
* [Scala.Js + React](./examples/js/) - Demonstrates DomZipper, invariants, actions, basics.
* [Selenium](./examples/jvm/src/test/scala/teststate/example/selenium/) - Demonstrates Selenium testing of external web content, using retry scheduling (instead of `Thread.sleep`), parallelism and concurrency.

# Support
If you like what I do
— my OSS libraries, my contributions to other OSS libs, [my programming blog](https://japgolly.github.io/blog/) —
and you'd like to support me, more content, more lib maintenance, [please become a patron](https://www.patreon.com/japgolly)!
I do all my OSS work unpaid so showing your support will make a big difference.

# DOM Zippers

- [Abstract Usage](#abstract-usage)
  - [Navigation](#navigation)
  - [Inspection](#inspection)
  - [Comonad](#comonad)
  - [DOM Collections](#dom-collections)
- [Concrete Usage](#concrete-usage)
  - [JS](#js)
  - [Playwright](#playwright)
  - [Selenium](#selenium)
  - [Jsoup](#jsoup)

A DOM zipper is an immutable data type that focuses on a specific element of your HTML,
has methods for inspecting the focused element,
and has methods for moving the focus around.

There is an abstract `DomZipper` and then there are implementations for
* JS (running in Scala.js)
* Playwright
* Selenium
* Jsoup
* FastAndSlow — fuses a fast DOM zipper and a slow DOM zipper together

## Abstract Usage

The following methods are available on all DOM zippers.

### Navigation

```scala
// These methods select a single sub-element
def apply(name: String, sel: String, which: MofN): F[DomZipper]
def apply(sel: String)                           : F[DomZipper]
def apply(sel: String, which: MofN)              : F[DomZipper]
def apply(name: String, sel: String)             : F[DomZipper]
def apply(sel: String, f: DomZipper => Boolean)  : F[DomZipper]

// These methods select a single direct-child element
def child(name: String, sel: String, which: MofN): F[DomZipper]
def child(sel: String)                           : F[DomZipper]
def child(which: MofN = MofN.Sole)               : F[DomZipper]
def child(sel: String, which: MofN)              : F[DomZipper]
def child(name: String, sel: String)             : F[DomZipper]
def child(sel: String, f: DomZipper => Boolean)  : F[DomZipper]

// Selects the parent element
def parent: F[DomZipper]

// Traverses the element and its parents (heading toward the document root)
// until it finds a node that matches the specified CSS selector.
def ancestor(sel: String): F[DomZipper]

// Finds an optional sub-element, fails if more than one result found
def find(sel: String, f: DomZipper => Boolean): F[Option[DomZipper]]
def findChild(sel: String, f: DomZipper => Boolean): F[Option[DomZipper]]
```

The `F[_]` in the result is for error-handling.
By default, `F = Id`, meaning a `DomZipper` is returned and errors are thrown as exceptions.
To change the error result type call `.failToOption`, or `.failToEither`.

The `name` arguments are an optional name to show in failure messages.

Examples:

```scala
val root: DomZipper = ???

// "form.login" is a CSS selector.
// This finds a form element with the class "login" and returns a new zipper with that element focused.
// If the element is not found, or more than one element is found, then an exception is thrown.
val loginForm = root("form.login")

// This finds all buttons in the login form, asserts that there are 2, then focuses the first.
val loginButton = loginForm("button", 1 of 2)

// Use .child if you want to focus a direct child
val usernameField = loginForm.child("input", 1 of 2)
```

### Inspection

```scala
def ariaRole: Option[String]
def checked: F[Boolean]
def classes: Set[String]
def count(sel: String): Int
def describe: String
def disabled: F[Boolean]
def dom: Dom
def editable: F[Boolean]
def enabled: F[Boolean]
def exists(sel: String): Boolean
def exists(sel: String, suchThat: DomZipper => Boolean): Boolean
def findSelfOrChildWithAttribute(attr: String): F[Option[DomZipper]]
def getAttribute(name: String): Option[String]
def hidden: F[Boolean]
def innerHTML: String
def innerText: String
def matches(css: String): F[Boolean]
def needAttribute(name: String): F[String]
def outerHTML: String
def readOnly: F[Boolean]
def selectedOption: F[DomCollection[Option]]
def selectedOptionText: F[Option[String]]
def tagName: String
def textContent: String
def value: F[String]
def visible: F[Boolean]
```

### Comonad

DOM Zippers are comonads. You can call `.map` and other methods.

```scala
def extract: A
def map[B](f: A => B): DomZipper[B]
def extend[B](f: DomZipper[A] => B): DomZipper[B]
def duplicate: DomZipper[DomZipper[A]]
def unmap: DomZipper[Dom]
```

### Other

```scala
def ensureConsistency[B](f: DomZipper => B): F[B]
def prepare[B](f: DomZipper => B): () => B
def startConsistencyCheck(): () => F[Unit]
```

See the [Selenium doc](./SELENIUM.md) for an explanation of consistency checks.

### DOM Collections

There is a data type called `DomCollection` that provides a handy DSL for working with collections of DOM elements.
Firstly, to create one, use one of the following methods.
* `01` means zero or one elements expected, result is an `Option`
* `0n` means zero or more elements expected, result is a `Vector`
* `1n` means one or more elements expected, result is a `Vector`

```scala
// Collects sub-elements that match a given CSS selector
def collect01(sel: String): DomCollection[Option]
def collect0n(sel: String): DomCollection[Vector]
def collect1n(sel: String): DomCollection[Vector]

// Collects direct children
def children01: DomCollection[Option]
def children0n: DomCollection[Vector]
def children1n: DomCollection[Vector]

// Collects direct children that match a given CSS selector
def children01(sel: String): DomCollection[Option]
def children0n(sel: String): DomCollection[Vector]
def children1n(sel: String): DomCollection[Vector]
```

Once you have a `DomCollection` you get access to the following methods:

```scala
// F[_] = the error handling type, usually just Id[A] = A
// C[_] = the collection type: either Option or Vector
def collect01: DomCollection[Option]
def collect0n: DomCollection[Vector]
def collect1n: DomCollection[Vector]
def doms: F[C[Dom]]
def extracts: F[C[A]]
def filter(f: DomZipper => Boolean): DomCollection[C]
def head: F[DomZipper]
def headOption: Option[DomZipper]
def innerHTMLs: F[C[String]]
def innerTexts: F[C[String]]
def isEmpty: Boolean
def last: F[DomZipper]
def lastOption: Option[DomZipper]
def map[B](f: DomZipper => B): F[C[B]]
def mapDoms[B](f: Dom => B): F[C[B]]
def mapExtracts[B](f: A => B): F[C[B]]
def nonEmpty: Boolean
def outerHTMLs: F[C[String]]
def singleton: F[DomZipper]
def size: Int
def traverse[B](f: DomZipper => F[B]): F[C[B]]
def traverseDoms[B](f: Dom => F[B]): F[C[B]]
def traverseExtracts[B](f: A => F[B]): F[C[B]]
def zippers: F[C[DomZipper]]
```

Example:

```scala
val form: DomZipper = ???
assertEquals(
  actual = form.collect0n("input[type=checkbox]").map(_.checked),
  expect = Vector(true, true, false))
```

## Concrete Usage

### JS

Here `Dom` is `org.scalajs.dom.Element`.
Creating a `DomZipperJs` requires an implicit `CssSelEngine` in scope (for example via `dom-zipper-sizzle`).

`DomZipperJs` has the following additional methods:

```scala
def domAs[D <: Dom](implicit ct: ClassTag[D]): F[D]
def domAsButton: F[html.Button]
def domAsHtml: F[html.Element]
def domAsInput: F[html.Input]
def domAsTextArea: F[html.TextArea]
def dynamicMethod[B](f: js.Dynamic => Any): Option[B]
def dynamicString(f: js.Dynamic => Any): String
def forceDomAs[D <: Dom]: D
```

Similarly, `DomCollection` gains the following additional methods:

```scala
def domsAs[D <: Dom: ClassTag]: F[C[D]]
def domsAsButton: F[C[html.Button]]
def domsAsHtml: F[C[html.Element]]
def domsAsInput: F[C[html.Input]]
def domsAsTextArea: F[C[html.TextArea]]
```

You create a new `DomZipperJs` via one of the following methods:

```scala
DomZipperJs(dom: Element)
DomZipperJs(name: String, dom: Element)
DomZipperJs.body
DomZipperJs.root
```

### Playwright

Here `Dom` is a Playwright `Locator`.

To create an instance, use:

```scala
DomZipperPlaywright(name: String, loc: Locator)
DomZipperPlaywright.html(page: Page)
DomZipperPlaywright.body(page: Page)
```

### Selenium

Here `Dom` is `() => WebElement` (a thunk, so call `zipper.dom().click()`).

There are two types of DOM zippers for Selenium.

Firstly there is the standard one: `DomZipperSelenium`. Create it via:

```scala
DomZipperSelenium(name: String, webElement: WebElement, driver: WebDriver)
DomZipperSelenium(name: String, webElement: WebElement) // uses implicit WebDriver
DomZipperSelenium(webElement: WebElement, driver: WebDriver)
DomZipperSelenium(webElement: WebElement) // uses implicit WebDriver
DomZipperSelenium.body(driver: WebDriver)
DomZipperSelenium.html(driver: WebDriver)
DomZipperSelenium.tag(tag: String, driver: WebDriver)
```

You'll normally use `.html` or `.body`.

The second kind of DOM zipper for Selenium is the `FastDomZipperSelenium`
which uses Jsoup on the fast paths, speeding up usage by 5-50x.

```scala
FastDomZipperSelenium.html(driver: WebDriver)
FastDomZipperSelenium.body(driver: WebDriver)
```

See [SELENIUM.md](SELENIUM.md) for Selenium tips and best practices.

### Jsoup

Here `Dom` is `JsoupElement` (wrapping `org.jsoup.nodes.Element`).
Because Jsoup parses static HTML, `.checked`, `.selectedOption`, and `.value` reflect HTML attributes rather than live browser state.

Create a `DomZipperJsoup` via one of the following methods:

```scala
DomZipperJsoup(doc: Document)
DomZipperJsoup(name: String, e: Element)
DomZipperJsoup.body(doc: Document)
DomZipperJsoup.html(doc: Document)
DomZipperJsoup.parseBody(bodyHtml: String)
DomZipperJsoup.parseHtml(html: String)
```

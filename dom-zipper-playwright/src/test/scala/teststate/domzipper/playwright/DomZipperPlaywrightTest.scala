package teststate.domzipper.playwright

import com.microsoft.playwright._
import japgolly.microlibs.testutil.TestUtil._
import teststate.domzipper.DomZipperException
import utest._

/*
:dep com.microsoft.playwright:playwright:1.65.2
import com.microsoft.playwright._
import scala.jdk.CollectionConverters._
val playwright = Playwright.create()
val browser = playwright.chromium().launch(new BrowserType.LaunchOptions().setHeadless(false))
val page = browser.newPage()
page.navigate("https://japgolly.github.io/scalajs-react/#examples/todo-2")
val demo = page.locator("css=section.demo")
*/

object DomZipperPlaywrightTest extends TestSuite {
  import Exports._

  lazy val playwright: Playwright =
    Playwright.create()

  override def utestAfterAll(): Unit =
    playwright.close()

  lazy val page: Page = {
    val testHtmlPath = TestUtil.testResource("test.html").getAbsolutePath
    val browser = playwright.chromium().launch()
    val page = browser.newPage()
    page.navigate("file://" + testHtmlPath)
    page.setDefaultTimeout(1000)
    page
  }

  lazy val $ : DomZipperPlaywright =
    DomZipperPlaywright.html(page)

  def name = $("#name")
  def nameLabelHtml = """<label for="name">Name:</label>"""
  def nameInputHtml = """<input type="text" id="name" name="user_name" value="Bob Loblaw" class=" a b  c ">"""
  def checkboxes = $.collect0n("input[type=checkbox]")

  override def tests = Tests {

    "outerHTML" - assertEq(name.outerHTML, nameInputHtml)

    "innerHTML" - assertEq($("div.name").innerHTML.split("\n").map(_.trim).mkString, nameLabelHtml + nameInputHtml)

    "innerText" - assertEq($("div.name").innerText, "Name: ")

    "value" - assertEq(name.value, "Bob Loblaw")

    "checkedT" - assertEq($("input[type=checkbox]", 1 of 2).checked, true)
    "checkedF" - assertEq($("input[type=checkbox]", 2 of 2).checked, false)

    "collect" - {
      assertEq(checkboxes.size, 2)
      assertEq(checkboxes.map(_.checked), Vector(true, false))
    }

    "classes" - {
      "none" - assertEq($("form").classes, Set.empty[String])
      "some" - assertEq(name.classes, Set("a", "b", "c"))
    }

    "selectedOption" - {
      "nonSelect" - assertEq($.failToOption.selectedOption.map(_ => ()), None)
      "explicit" - assertEq($("select", 1 of 2).selectedOptionText, Some("Saab"))
      "default" - assertEq($("select", 2 of 2).selectedOptionText, Some("A"))
      "live" - {
        val select = $("select", 1 of 2)
        select.dom.selectOption("audi")
        try
          assertEq(select.selectedOptionText, Some("Audi"))
        finally {
          select.dom.selectOption("saab")
          ()
        }
      }
    }

    "findSelfOrChildWithAttribute" - {
      def attr = "data-coding"
      def html = """<label for="coding" data-coding="1">Coding</label>"""
      def child = $.findSelfOrChildWithAttribute(attr)
      "child" - assertEq(child.map(_.outerHTML), Some(html))
      "self" - assertEq(child.flatMap(_.findSelfOrChildWithAttribute(attr).map(_.outerHTML)), Some(html))
    }

    "matches" - {
      val x = $("input[type=checkbox]", 1 of 2)
      assert(x.matches("input"))
      assert(!x.matches("a"))
      assert(x.matches("input[type=checkbox]"))
      assert(!x.matches("input[type=text]"))
      assert(x.matches("div > input"))
      assert(!x.matches("body a input"))
    }

    "child" - {
      "sole" - assertEq($("form").child("h3").innerText, "HI")
      "nOfM" - assertEq($("form").child("div", 2 of 3)("h3").innerText, "EH??")
    }

    "children" - {
      "nullary" - assertEq(
        $("form").children1n.map(_.tagName.toLowerCase),
        Vector("div", "select", "select", "div", "h3", "div", "section"))

      "sel" - assertEq($("form").children1n("h3").innerTexts, Vector("HI"))
    }

    "parentAndChild" - {
      val c = $("form").child("div", 3 of 3)("h3")
      assertEq(c.outerHTML, "<h3>EH?</h3>")
      assertEq(c.parent.outerHTML, "<div><h3>EH?</h3></div>")
      assertEq(c.parent.child().outerHTML, "<h3>EH?</h3>")
    }

    "parentMissingFailToOption" - {
      assertEq($.failToOption.parent.isEmpty, true)
    }

    "parentMissingFailToEither" - {
      val res = $.failToEither.parent
      assert(res.isLeft)
      assertContains(res.left.getOrElse(""), "Element doesn't have a parent.")
    }

    "valueEnrichErr" - {
      val Left(err) = $("form").failToEither.value
      assertContains(err, "DESC:")
      assertContains(err, "HTML:")
    }

    "disabledAndEnabled" - {
      "input" - {
        assertEq(name.disabled, false)
        assertEq(name.enabled, true)
        assertEq($("#disabled-input").disabled, true)
        assertEq($("#disabled-input").enabled, false)
      }
      "button" - {
        assertEq($("#enabled-btn").disabled, false)
        assertEq($("#enabled-btn").enabled, true)
        assertEq($("#disabled-btn").disabled, true)
        assertEq($("#disabled-btn").enabled, false)
      }
      "fieldsetDisabled" - {
        assertEq($("#fs-disabled-input").disabled, true)
        assertEq($("#fs-disabled-input").enabled, false)
        assertEq($("#fs-legend-input").disabled, false)
        assertEq($("#fs-legend-input").enabled, true)
      }
      "ariaRole" - {
        assertEq($("#aria-tb").disabled, false)
        assertEq($("#aria-tb").enabled, true)
        assertEq($("#aria-tb-dis").disabled, true)
        assertEq($("#aria-tb-dis").enabled, false)
      }
      "ariaAncestor" - {
        assertEq($("#aria-dis-child-btn").disabled, true)
        assertEq($("#aria-dis-child-btn").enabled, false)
      }
      "plainElement" - {
        assertEq($("#ce-aria-disabled").disabled, false)
        assertEq($("#ce-aria-disabled").enabled, true)
        assertEq($("#multiline-class").disabled, false)
        assertEq($("#multiline-class").enabled, true)
      }
      "live" - {
        page.evaluate("() => { document.querySelector('#enabled-btn').disabled = true }")
        try {
          assertEq($("#enabled-btn").disabled, true)
          assertEq($("#enabled-btn").enabled, false)
        } finally {
          page.evaluate("() => { document.querySelector('#enabled-btn').disabled = false }")
          ()
        }
      }
    }

    "readOnly" - {
      assertEq(name.readOnly, false)
      assertEq($("#readonly-input").readOnly, true)
      assertEq($("#notes").readOnly, false)
      assertEq($("#readonly-notes").readOnly, true)

      page.evaluate("() => { document.querySelector('#name').readOnly = true; document.querySelector('#notes').readOnly = true }")
      try {
        assertEq(name.readOnly, true)
        assertEq($("#notes").readOnly, true)
      } finally {
        page.evaluate("() => { document.querySelector('#name').readOnly = false; document.querySelector('#notes').readOnly = false }")
        ()
      }

      assert($("form").failToOption.readOnly.isEmpty)
      assert($("#multiline-class").failToOption.readOnly.isEmpty)
      assert($("select", 1 of 2).failToOption.readOnly.isEmpty)
      assert($("#enabled-btn").failToOption.readOnly.isEmpty)
      val Left(err) = $("form").failToEither.readOnly
      assertContains(err, "DESC:")
      assertContains(err, "HTML:")
      intercept[DomZipperException] {
        $("form").readOnly
        ()
      }
      ()
    }

    "editable" - {
      "input" - {
        assertEq(name.editable, true)
        assertEq($("#disabled-input").editable, false)
        assertEq($("#readonly-input").editable, false)
      }
      "textarea" - {
        assertEq($("#notes").editable, true)
        assertEq($("#readonly-notes").editable, false)
      }
      "select" - {
        val sel = $("select", 2 of 2)
        assertEq(sel.editable, true)
        sel.dom.evaluate("el => { el.disabled = true }")
        try
          assertEq(sel.editable, false)
        finally {
          sel.dom.evaluate("el => { el.disabled = false }")
          ()
        }
      }
      "fieldsetDisabled" - {
        assertEq($("#fs-disabled-input").editable, false)
        assertEq($("#fs-legend-input").editable, true)
      }
      "contentEditable" - {
        assertEq($("#ce-true").editable, true)
        assertEq($("#ce-child").editable, true)
        assertEq($("#ce-aria-disabled").editable, true)
        assertEq($("#ce-role-disabled").editable, false)
        assert($("#ce-false").failToOption.editable.isEmpty)
      }
      "ariaRole" - {
        assertEq($("#aria-tb").editable, true)
        assertEq($("#aria-tb-ro").editable, false)
        assertEq($("#aria-tb-dis").editable, false)
      }
      "live" - {
        page.evaluate("() => { document.querySelector('#name').readOnly = true; document.querySelector('#notes').disabled = true }")
        try {
          assertEq(name.editable, false)
          assertEq($("#notes").editable, false)
        } finally {
          page.evaluate("() => { document.querySelector('#name').readOnly = false; document.querySelector('#notes').disabled = false }")
          ()
        }
      }
      "nonEditable" - {
        assert($("form").failToOption.editable.isEmpty)
        assert($("#multiline-class").failToOption.editable.isEmpty)
        assert($("#enabled-btn").failToOption.editable.isEmpty)
        val Left(err) = $("form").failToEither.editable
        assertContains(err, "DESC:")
        assertContains(err, "HTML:")
        intercept[DomZipperException] {
          $("form").editable
          ()
        }
        ()
      }
    }

    "visibleAndHidden" - {
      "normal" - {
        assertEq($("#vis-normal").visible, true)
        assertEq($("#vis-normal").hidden, false)
      }
      "displayNone" - {
        assertEq($("#vis-display-none").visible, false)
        assertEq($("#vis-display-none").hidden, true)
        assertEq($("#vis-display-none-child").visible, false)
        assertEq($("#vis-display-none-child").hidden, true)
      }
      "cssClass" - {
        assertEq($("#vis-css-hidden").visible, false)
        assertEq($("#vis-css-hidden").hidden, true)
      }
      "hiddenAttr" - {
        assertEq($("#vis-hidden-attr").visible, false)
        assertEq($("#vis-hidden-attr").hidden, true)
        assertEq($("#vis-hidden-attr-child").visible, false)
      }
      "inputHidden" - {
        assertEq($("#vis-input-hidden").visible, false)
        assertEq($("#vis-input-hidden").hidden, true)
      }
      "visibility" - {
        assertEq($("#vis-visibility-hidden").visible, false)
        assertEq($("#vis-visibility-child").visible, false)
        assertEq($("#vis-visibility-override").visible, true)
        assertEq($("#vis-visibility-override").hidden, false)
      }
      "opacityZero" - {
        assertEq($("#vis-opacity-zero").visible, true)
        assertEq($("#vis-opacity-zero").hidden, false)
      }
      "zeroSize" - {
        assertEq($("#vis-zero-size").visible, false)
        assertEq($("#vis-zero-size").hidden, true)
      }
      "displayContents" - {
        assertEq($("#vis-display-contents").visible, true)
        assertEq($("#vis-display-contents").hidden, false)
      }
      "live" - {
        page.evaluate("() => { document.querySelector('#vis-normal').style.display = 'none' }")
        try {
          assertEq($("#vis-normal").visible, false)
          assertEq($("#vis-normal").hidden, true)
        } finally {
          page.evaluate("() => { document.querySelector('#vis-normal').style.display = '' }")
          ()
        }
      }
    }

    "textContent" - {
      "basic" - {
        assertEq($("h3", _.innerText == "HI").textContent, "HI")
        assertEq(name.textContent, "")
      }
      "hiddenElement" - {
        assertEq($("#vis-display-none").textContent, "nope")
        assertEq($("#tc-mixed").innerText, "shown")
        assertEq($("#tc-mixed").textContent, "shownhidden")
      }
      "preservesWhitespace" - {
        assertEq($("#tc-whitespace").innerText, "hello world")
        assertEq($("#tc-whitespace").textContent, "  hello   world  ")
      }
      "textContents" - assertEq($("form").children1n("h3").textContents, Vector("HI"))
    }

    "ariaRole" - {
      "implicitFormControls" - {
        assertEq(name.ariaRole, Some("textbox"))
        assertEq($("input[type=checkbox]", 1 of 2).ariaRole, Some("checkbox"))
        assertEq($("input[type=radio]", 1 of 2).ariaRole, Some("radio"))
        assertEq($("#notes").ariaRole, Some("textbox"))
        assertEq($("#enabled-btn").ariaRole, Some("button"))
        assertEq($("select", 1 of 2).ariaRole, Some("combobox"))
        assertEq($("#vis-input-hidden").ariaRole, None)
      }
      "implicitElements" - {
        assertEq($("h3", _.innerText == "HI").ariaRole, Some("heading"))
        assertEq($("#aria-link").ariaRole, Some("link"))
        assertEq($("#aria-no-href").ariaRole, None)
        assertEq($("form").ariaRole, Some("form"))
      }
      "explicit" - {
        assertEq($("#aria-tb").ariaRole, Some("textbox"))
        assertEq($("#aria-none").ariaRole, None)
        assertEq($("#aria-pres").ariaRole, None)
      }
      "generic" - {
        assertEq($("#multiline-class").ariaRole, None)
        assertEq($("#aria-section").ariaRole, None)
      }
    }

    "ancestor" - {
      def eh = $("form").child("div", 3 of 3)("h3")

      "self" - {
        assertEq(name.ancestor("input").outerHTML, nameInputHtml)
        assertEq(name.ancestor("#name").outerHTML, nameInputHtml)
      }
      "parent" - assertEq(name.ancestor("div").classes, Set("name"))
      "nearest" - assertEq(eh.ancestor("div").outerHTML, "<div><h3>EH?</h3></div>")
      "distant" - {
        assertEq(eh.ancestor("form").tagName.toLowerCase, "form")
        assertEq(eh.ancestor("body").tagName.toLowerCase, "body")
      }
      "comma" - {
        assertEq(name.ancestor("form, div.name").tagName.toLowerCase, "div")
        assertEq(eh.ancestor("form, section").tagName.toLowerCase, "form")
      }
      "chaining" - assertEq(name.ancestor("form")("#music").getAttribute("value"), Some("music"))
      "notFound" - {
        assert(name.failToOption.ancestor("section").isEmpty)
        val Left(err) = name.failToEither.ancestor("section")
        assertContains(err, "DESC:")
        assertContains(err, "HTML:")
        intercept[DomZipperException] {
          name.ancestor("section")
          ()
        }
        ()
      }
      "invalidSelector" - {
        assert(name.failToOption.ancestor("div >").isEmpty)
        assert(name.failToEither.ancestor("div >").isLeft)
      }
    }

    "valueControlsAndLive" - {
      assertEq($("#no-val-attr").value, "")
      assertEq($("#notes").value, "hello")
      assertEq($("select", 1 of 2).value, "saab")
      assertEq($("#enabled-btn").value, "ok")

      val n = name
      n.dom.fill("Bob Loblaw Jr")
      try
        assertEq(n.value, "Bob Loblaw Jr")
      finally
        n.dom.fill("Bob Loblaw")
    }

    "checkedLiveAndRadio" - {
      assertEq($("input[type=radio]", 1 of 2).checked, true)
      assertEq($("input[type=radio]", 2 of 2).checked, false)

      val cb = $("input[type=checkbox]", 1 of 2)
      assertEq(cb.checked, true)
      cb.dom.uncheck()
      try
        assertEq(cb.checked, false)
      finally
        cb.dom.check()

      assertEq($("form").failToOption.checked, None)
      assert($("form").failToEither.checked.isLeft)
    }

    "predicateQueries" - {
      "applyMatch" - assertEq($("h3", _.innerText == "HI").outerHTML, "<h3>HI</h3>")
      "applyNoMatch" - assert($.failToOption("h3", _.innerText == "NOPE").isEmpty)
      "applyMultipleMatch" - assert($.failToOption("h3", _.innerText.startsWith("EH")).isEmpty)

      "childMatch" - assertEq($("form").child("h3", _.innerText == "HI").outerHTML, "<h3>HI</h3>")
      "childIgnoresGrandchild" - assert($("form").failToOption.child("h3", _.innerText == "EH??").isEmpty)
      "childMultipleMatch" - assert($("form").failToOption.child("div", _.exists("h3")).isEmpty)

      "findMatch" - assertEq($.find("h3", _.innerText == "HI").map(_.outerHTML), Some("<h3>HI</h3>"))
      "findNoMatch" - assertEq($.find("h3", _.innerText == "NOPE").map(_.outerHTML), None)
      "findMultipleMatch" - assert($.failToOption.find("h3", _.innerText.startsWith("EH")).isEmpty)

      "findChildMatch" - assertEq($("form").findChild("h3", _.innerText == "HI").map(_.outerHTML), Some("<h3>HI</h3>"))
      "findChildIgnoresGrandchild" - assertEq($("form").findChild("h3", _.innerText == "EH??").map(_.outerHTML), None)
      "findChildMultipleMatch" - assert($("form").failToOption.findChild("div", _.exists("h3")).isEmpty)
    }

    "countAndExists" - {
      assertEq($.count("h3"), 3)
      assertEq($.count("pre"), 0)
      assert($.exists("h3"))
      assert(!$.exists("pre"))
      assert($.exists("h3", _.innerText == "HI"))
      assert(!$.exists("h3", _.innerText == "NOPE"))
    }

    "editables" - {
      val extra = $("#extra")
      assertEq(extra.editables0n.map(_.getAttribute("id")), Vector(Some("no-val-attr"), Some("notes")))
      assertEq(extra.editables1n.map(_.getAttribute("id")), Vector(Some("no-val-attr"), Some("notes")))
      assertEq($("div.name").editables01.map(_.getAttribute("id")), Some(Some("name")))
    }

    "classesMultilineWhitespace" - {
      assertEq($("#multiline-class").classes, Set("alpha", "beta", "gamma"))
    }

    "matchesInvalidSelector" - {
      assertEq($("form").failToOption.matches("form"), Some(true))
      assertEq($("form").failToOption.matches("div >"), None)
      assert($("form").failToEither.matches("div >").isLeft)
    }

    "childrenCommaAndContainers" - {
      assertEq($("form").children0n("select, h3").map(_.tagName.toLowerCase), Vector("select", "select", "h3"))
      assertEq($("form").children01("h3").map(_.innerText), Some("HI"))
      assertEq($("form").children01("pre").map(_.innerText), None)
      assert($("form").failToOption.children01("select").zippers.isEmpty)
      assertEq($("form").children0n("input").size, 0)
      assert($("form").failToOption.child("input").isEmpty)
      assertEq($("form").children0n("div > h3").size, 0)
    }

    "attributes" - {
      assertEq(name.getAttribute("name"), Some("user_name"))
      assertEq(name.getAttribute("missing"), None)
      assertEq(name.needAttribute("name"), "user_name")
      assert(name.failToOption.needAttribute("missing").isEmpty)
    }

    "bodyScrubConsistencyAndThrowErrors" - {
      assertEq(DomZipperPlaywright.body(page).classes, Set("haha"))
      assertEq($("h3", _.innerText == "HI").scrubHtml(_.replace("HI", "BYE")).outerHTML, "<h3>BYE</h3>")

      intercept[java.lang.AssertionError] {
        DomZipperPlaywright("multi", page.locator("css=h3"))
        ()
      }

      val zOpt = DomZipperPlaywright.failToOption.body(page)
      assertEq(zOpt.ensureConsistency(_("#multiline-class").map(_.innerText)), Some(Some("text")))
      val inconsistent =
        try {
          zOpt.ensureConsistency { d =>
            page.evaluate("() => { document.querySelector('#multiline-class').textContent = 'changed' }")
            d("#multiline-class").map(_.innerText)
          }
        } finally {
          page.evaluate("() => { document.querySelector('#multiline-class').textContent = 'text' }")
          ()
        }
      assertEq(inconsistent, None)

      val zThrow = $.failToOption.throwErrors
      intercept[DomZipperException] {
        zThrow("nonexistent")
        ()
      }
      ()
    }

  }
}

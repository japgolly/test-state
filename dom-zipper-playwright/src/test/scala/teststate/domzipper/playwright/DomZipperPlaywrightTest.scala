package teststate.domzipper.playwright

import com.microsoft.playwright._
import japgolly.microlibs.testutil.TestUtil._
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
        select.dom.locator.selectOption("audi")
        try
          assertEq(select.selectedOptionText, Some("Audi"))
        finally {
          select.dom.locator.selectOption("saab")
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

  }
}

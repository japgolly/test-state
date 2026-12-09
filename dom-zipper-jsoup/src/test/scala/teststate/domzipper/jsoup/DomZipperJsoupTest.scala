package teststate.domzipper.jsoup

import cats.instances.int._
import cats.instances.option._
import cats.instances.set._
import cats.instances.string._
import cats.instances.vector._
import japgolly.microlibs.testutil.TestUtil._
import org.jsoup.Jsoup
import scala.collection.mutable.ListBuffer
import teststate.domzipper.DomZipper.{CssSelResult, Layer}
import teststate.domzipper.jsoup.Exports._
import teststate.domzipper.{DomZipper, DomZipperBase, DomZipperException, DomZippersFastAndSlow, ErrorHandler}
import utest._

object DomZipperJsoupTest extends TestSuite {

  implicit def htmlScrub: HtmlScrub =
    HtmlScrub.default >> HtmlScrub.joinLines

  val htmlSource =
    """
      |<!DOCTYPE html>
      |<html>
      |<head></head>
      |<body>
      |
      |  <form>
      |    <div class="name">
      |      <label for="name">Name:</label>
      |      <input type="text" id="name" name="user_name" value="Bob Loblaw" class=" a b  c ">
      |    </div>
      |    <select>
      |      <option value="volvo">Volvo</option>
      |      <option value="saab" selected="selected">Saab</option>
      |      <option value="mercedes">Mercedes</option>
      |      <option value="audi">Audi</option>
      |    </select>
      |    <select>
      |      <option value="a">A</option>
      |      <option value="b">B</option>
      |    </select>
      |    <div>
      |      <h3>EH??</h3>
      |      <input type="checkbox" id="coding" name="interest" value="coding" checked>
      |      <label for="coding" data-coding="1">Coding</label>
      |    </div>
      |    <h3>HI</h3>
      |    <div>
      |      <div><h3>EH?</h3></div>
      |      <input type="checkbox" id="music" name="interest" value="music">
      |      <label for="music">Music</label>
      |    </div>
      |  </form>
      |
      |</body>
      |</html>
    """.stripMargin

  lazy val $ : DomZipperJsoup =
    DomZipperJsoup(Jsoup.parse(htmlSource))

  def name = $("#name")
  def nameLabelHtml = """<label for="name">Name:</label>"""
  def nameInputHtml = """<input type="text" id="name" name="user_name" value="Bob Loblaw" class=" a b  c ">"""
  def checkboxes = $.collect0n("input[type=checkbox]")

  private final class ProbeZipper[F[_], A](
    override protected val layers: DomZipperBase.Layers[JsoupElement],
    override protected val peek: DomZipperBase.Layers[JsoupElement] => A,
    capableSelected: Boolean
  )(implicit
    override protected val $: DomZipper.CssSelEngine[JsoupElement, JsoupElement],
    override protected[domzipper] val htmlScrub: HtmlScrub,
    override protected val F: ErrorHandler[F]
  ) extends DomZipperBase.WithStore[F, JsoupElement, A, ProbeZipper] {
    override protected def newStore[B](pos: Pos, peek: Peek[B]) = new ProbeZipper(pos, peek, capableSelected)
    override def isCapable(c: DomZipper.Capability) = capableSelected && c == DomZipper.Capability.Selected
    override def unmap = new ProbeZipper(layers, _.latest.dom, capableSelected)
    override protected def self = this
    override protected def copySelf[G[_]](h: HtmlScrub, g: ErrorHandler[G]) = new ProbeZipper(layers, peek, capableSelected)($, h, g)
    override protected def rawChildren: CssSelResult[JsoupElement] = dom.children
    override protected def rawChildren(sel: String): CssSelResult[JsoupElement] = dom.selectChildren(sel)
    override protected def _parent: F[JsoupElement] = F.option(dom.parent, enrichErr("No parent"))
    override def matches(sel: String): F[Boolean] = F pass dom.matches(sel)
    override def getAttribute(name: String): Option[String] = dom.attr(name)
    override protected[domzipper] def _outerHTML = dom.outerHtml
    override protected[domzipper] def _innerHTML = dom.innerHtml
    override def innerText: String = dom.innerText
    override def textContent: String = dom.textContent
    override def value: F[String] = F pass dom.underlying.`val`()
    override def checked: F[Boolean] = F pass dom.isSelected
    override def disabled: F[Boolean] = F pass dom.attr("disabled").nonEmpty
    override def readOnly: F[Boolean] = F pass dom.attr("readonly").nonEmpty
    override def editable: F[Boolean] = F pass (dom.attr("disabled").isEmpty && dom.attr("readonly").isEmpty)
    override def visible: F[Boolean] = F pass dom.attr("hidden").isEmpty
    override protected def _ancestor(sel: String): Option[JsoupElement] =
      Option(dom.underlying.closest(sel)).map(JsoupElement.apply)
    override def classes: Set[String] = dom.classNames
    override def tagName = dom.getTagName
  }

  private def mkProbeSelect[F[_]](html: String, capableSelected: Boolean, liveSel: Option[String])
                                 (implicit eh: ErrorHandler[F]): (ProbeZipper[F, JsoupElement], ListBuffer[String]) = {
    val queries = ListBuffer.empty[String]
    implicit val eng: DomZipper.CssSelEngine[JsoupElement, JsoupElement] =
      DomZipper.CssSelEngine { (css, parent) =>
        queries += css
        if (css == "option:checked")
          liveSel.fold(Vector.empty[JsoupElement])(s => parent.select(s))
        else
          parent.select(css)
      }
    val el = Jsoup.parse(s"<html>$html</html>").selectFirst("select")
    val z = new ProbeZipper[F, JsoupElement](
      DomZipperBase.Layers init Layer("select", "", JsoupElement(el)),
      _.latest.dom,
      capableSelected)
    (z, queries)
  }

  override def tests = Tests {

    "outerHTML" - assertEq(name.outerHTML, nameInputHtml)

    "innerHTML" - assertEq($("div.name").innerHTML.split("\n").map(_.trim).mkString, s"$nameLabelHtml $nameInputHtml")

    "innerText" - assertEq($("div.name").innerText, "Name:")

    "value" - {
      def parse(html: String) = DomZipperJsoup.parseBody(html)

      "input" - assertEq(name.value, "Bob Loblaw")
      "inputEmpty" - assertEq(parse("""<input type="text">""").apply("input").value, "")
      "textarea" - {
        assertEq(parse("<textarea>hello world</textarea>").apply("textarea").value, "hello world")
        assertEq(parse("<textarea></textarea>").apply("textarea").value, "")
      }
      "button" - {
        assertEq(parse("""<button value="ok">OK</button>""").apply("button").value, "ok")
        assertEq(parse("<button>OK</button>").apply("button").value, "")
      }
      "option" - {
        assertEq(parse("""<select><option value="v1">Label</option></select>""").apply("option").value, "v1")
        assertEq(parse("<select><option>Label</option></select>").apply("option").value, "Label")
      }
      "select" - {
        assertEq($("select", 1 of 2).value, "saab")
        assertEq($("select", 2 of 2).value, "a")
        assertEq(parse("<select><option selected>Plain</option></select>").apply("select").value, "Plain")
        assertEq(parse("""<select multiple><option value="a">A</option></select>""").apply("select").value, "")
        assertEq(parse("<select></select>").apply("select").value, "")
      }
      "attrFallback" - {
        assertEq(parse("""<ul><li value="3">Three</li></ul>""").apply("li").value, "3")
        assertEq(parse("""<progress value="50" max="100"></progress>""").apply("progress").value, "50")
      }
      "nonValueElementFails" - {
        val Left(formErr) = $("form").failToEither.value
        assertContains(formErr, ".value failed on <form>.")
        val Left(divErr) = $("div.name").failToEither.value
        assertContains(divErr, ".value failed on <div>.")
        assertEq($("form").failToOption.value, None)
      }
    }

    "checkedT" - assertEq($("input[type=checkbox]", 1 of 2).checked, true)
    "checkedF" - assertEq($("input[type=checkbox]", 2 of 2).checked, false)

    "collect" - {
      assertEq(checkboxes.size, 2)
      assertEq(checkboxes.mapDoms(_.isSelected), Vector(true, false))
      assertEq(checkboxes.map(_.checked), Vector(true, false))
    }

    "editables" - {
      val z = DomZipperJsoup.parseBody(
        """<form>
          |  <input id="i1" type="text">
          |  <input id="i2" type="text" disabled>
          |  <textarea id="t1"></textarea>
          |  <textarea id="t2" disabled="disabled"></textarea>
          |  <select id="s1"><option>a</option></select>
          |  <select id="s2" disabled><option>b</option></select>
          |</form>""".stripMargin)
      assertEq(z.editables0n.map(_.getAttribute("id")), Vector(Some("i1"), Some("t1"), Some("s1")))
      assertEq(z.editables1n.map(_.getAttribute("id")), Vector(Some("i1"), Some("t1"), Some("s1")))
      val single = DomZipperJsoup.parseBody("""<div><input id="only"><input id="off" disabled></div>""")
      assertEq(single.editables01.map(_.getAttribute("id")), Some(Some("only")))
    }

    "classes" - {
      "none" - assertEq($("form").classes, Set.empty[String])
      "some" - assertEq(name.classes, Set("a", "b", "c"))
    }

    "selectedOption" - {
      def parseSelect(html: String) = DomZipperJsoup.parseBody(html).apply("select")

      "nonSelect" - assertEq($.failToOption.selectedOption.map(_ => ()), None)
      "explicit" - assertEq($("select", 1 of 2).selectedOptionText, Some("Saab"))
      "default" - assertEq($("select", 2 of 2).selectedOptionText, Some("A"))
      "firstDisabled" - assertEq(
        parseSelect("<select><option disabled>A</option><option>B</option><option>C</option></select>").selectedOptionText,
        Some("B"))
      "allDisabled" - assertEq(
        parseSelect("<select><option disabled>A</option><option disabled>B</option></select>").selectedOptionText,
        None)
      "selectedDisabled" - assertEq(
        parseSelect("<select><option selected disabled>Choose</option><option>A</option></select>").selectedOptionText,
        Some("Choose"))
      "multipleNoSelected" - assertEq(
        parseSelect("<select multiple><option>A</option><option>B</option></select>").selectedOptionText,
        None)
      "sizeGt1NoSelected" - assertEq(
        parseSelect("""<select size="3"><option>A</option><option>B</option></select>""").selectedOptionText,
        None)
      "sizeGt1WithSpaces" - assertEq(
        parseSelect("""<select size=" 2 "><option>A</option><option>B</option></select>""").selectedOptionText,
        None)
      "sizeGt1Explicit" - assertEq(
        parseSelect("""<select size="3"><option>A</option><option selected>B</option></select>""").selectedOptionText,
        Some("B"))
      "size1Default" - assertEq(
        parseSelect("""<select size="1"><option>A</option><option>B</option></select>""").selectedOptionText,
        Some("A"))
      "empty" - assertEq(parseSelect("<select></select>").selectedOptionText, None)

      "capableBackend" - {
        implicit val eh: ErrorHandler[ErrorHandler.Id] = ErrorHandler.Throw

        "baseEmptyDoesNotFallback" - {
          val (z, queries) = mkProbeSelect[ErrorHandler.Id]("<select><option>A</option><option>B</option></select>", true, None)
          assertEq(z.selectedOptionText, None)
          assertEq(queries.toVector, Vector("option:checked"))
        }

        "baseLiveSelection" - {
          val (z, queries) = mkProbeSelect[ErrorHandler.Id]("<select><option selected>A</option><option id='b'>B</option></select>", true, Some("#b"))
          assertEq(z.selectedOptionText, Some("B"))
          assertEq(queries.toVector, Vector("option:checked"))
        }

        "slowOnlyUsesOptionChecked" - {
          val (z, queries) = mkProbeSelect[ErrorHandler.Id]("<select><option selected>A</option><option id='b'>B</option></select>", true, Some("#b"))
          val slow = DomZippersFastAndSlow.slowOnly[ErrorHandler.Id, ProbeZipper, JsoupElement, JsoupElement](z)
          assertEq(slow.selectedOptionText, Some("B"))
          assertEq(queries.toVector, Vector("option:checked"))
        }

        "slowOnlyEmptyDoesNotFallback" - {
          val (z, queries) = mkProbeSelect[ErrorHandler.Id]("<select><option>A</option><option>B</option></select>", true, None)
          val slow = DomZippersFastAndSlow.slowOnly[ErrorHandler.Id, ProbeZipper, JsoupElement, JsoupElement](z)
          assertEq(slow.selectedOptionText, None)
          assertEq(queries.toVector, Vector("option:checked"))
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
      "nameOnSuccess" - {
        val c = $("form").child("FirstDiv", "div", 1 of 3)
        assertContains(c.describe, "FirstDiv")
      }
      "err0" - {
        val Left(actual) = $("form").failToEither.child("MyButton", "button")
        val expect = "MyButton query failed: [> button]. Expected 1 results, not 0."
        assertContains(actual, expect)
      }
    }

    "children" - {
      "nullary" - assertEq(
        $("form").children1n.map(_.tagName.toLowerCase),
        Vector("div", "select", "select", "div", "h3", "div"))

      "sel" - assertEq($("form").children1n("h3").innerTexts, Vector("HI"))
    }

    "parentAndChild" - {
      val c = $("form").child("div", 3 of 3)("h3")
      assertEq(c.outerHTML, "<h3>EH?</h3>")
      assertEq(c.parent.outerHTML, "<div><h3>EH?</h3></div>")
      assertEq(c.parent.child().outerHTML, "<h3>EH?</h3>")
    }

    "collectErrMsgs" - {
      "1n" - {
        val expect =
          """
            |Query failed: [pre]. Expected [1,n] results, not 0.
            |DESC: root -> .name
            |HTML: <div class="name"><label for="name">Name:</label> <input type="text" id="name" name="user_name" value="Bob Loblaw" class=" a b  c "></div>
          """.stripMargin.trim
        val Left(actual) = $(".name").failToEither.collect1n("pre").zippers
        assertMultiline(actual, expect)
      }
      "01" - {
        val expect =
          """
            |Query failed: [option]. Expected [0,1] results, not 2.
            |DESC: root -> form -> select
            |HTML: <select> <option value="a">A</option> <option value="b">B</option> </select>
          """.stripMargin.trim
        val Left(actual) = $("form")("select", 2 of 2).failToEither.collect01("option").zippers
        assertMultiline(actual, expect)
      }
      "01FilterStrict" - {
        val expect =
          """
            |Query failed: [option]. Expected [0,1] results, not 2.
            |DESC: root -> form -> select
            |HTML: <select> <option value="a">A</option> <option value="b">B</option> </select>
          """.stripMargin.trim
        val Left(actual) = $("form")("select", 2 of 2).failToEither.collect01("option").filter(_.value == Right("a")).zippers
        assertMultiline(actual, expect)
      }
    }

    "fastAndSlowConsistency" - {
      implicit def errorHandler: ErrorHandler[Option] = ErrorHandler.ReturnOption
      val slowDoc = Jsoup.parse("<div><h3>Before</h3></div>")
      val slow = DomZipperJsoup.failToOption(slowDoc)
      val fast = DomZipperJsoup.failToOption.parseHtml(slow.outerHTML)
      val both = DomZippersFastAndSlow[Option, DomZipperJsoupF, JsoupElement, JsoupElement, DomZipperJsoupF, JsoupElement, JsoupElement](fast, slow)

      val res = both.ensureConsistency { d =>
        slowDoc.selectFirst("h3").text("After") // mutate live 'slow' DOM mid-observation
        d.innerText
      }
      assertEq(res, None)
    }

    "fastAndSlowCollect01FilterStrict" - {
      implicit def errorHandler: ErrorHandler[Option] = ErrorHandler.ReturnOption
      val doc = Jsoup.parse("<div><button>Cancel</button><button>Submit</button></div>")
      val slow = DomZipperJsoup.failToOption(doc)
      val fast = DomZipperJsoup.failToOption.parseHtml(slow.outerHTML)
      val both = DomZippersFastAndSlow[Option, DomZipperJsoupF, JsoupElement, JsoupElement, DomZipperJsoupF, JsoupElement, JsoupElement](fast, slow)
      val res = both.collect01("button").filter(_.innerText == "Submit").zippers
      assert(res.isEmpty)
    }

    "fastAndSlowCollect01FilterValid" - {
      implicit def errorHandler: ErrorHandler[Option] = ErrorHandler.ReturnOption
      val doc = Jsoup.parse("<div><button>Submit</button></div>")
      val slow = DomZipperJsoup.failToOption(doc)
      val fast = DomZipperJsoup.failToOption.parseHtml(slow.outerHTML)
      val both = DomZippersFastAndSlow[Option, DomZipperJsoupF, JsoupElement, JsoupElement, DomZipperJsoupF, JsoupElement, JsoupElement](fast, slow)
      val res = both.collect01("button").filter(_.innerText == "Submit").zippers
      assert(res.isDefined)
      assert(res.get.isDefined)
      assertEq(res.get.get.innerText, "Submit")
      assertEq(res.get.get.dom().map(_.innerText), Some("Submit"))
    }

    "fastAndSlowCmapDesync" - {
      type E[A] = Either[String, A]
      implicit def errorHandler: ErrorHandler[E] = ErrorHandler.ReturnEither

      def mkBoth(html: String) = {
        val doc = Jsoup.parse(html)
        val slow = DomZipperJsoup.failToEither(doc)
        val fast = DomZipperJsoup.failToEither.parseHtml(slow.outerHTML)
        val both = DomZippersFastAndSlow[E, DomZipperJsoupF, JsoupElement, JsoupElement, DomZipperJsoupF, JsoupElement, JsoupElement](fast, slow)
        (doc, both)
      }

      "collect0nElementRemoved" - {
        val (doc, both) = mkBoth("<div><button>Cancel</button><button>Submit</button></div>")
        val Right(btns) = both.collect0n("button").zippers
        doc.select("button").last().remove()
        val res = btns(1).dom()
        assert(res.isLeft)
        assertContains(res.left.getOrElse(""), "Inconsistency detected")
      }

      "collect01ElementRemoved" - {
        val (doc, both) = mkBoth("<div><button>Submit</button></div>")
        val Right(Some(btn)) = both.collect01("button").zippers
        doc.selectFirst("button").remove()
        val res = btn.dom()
        assert(res.isLeft)
        assertContains(res.left.getOrElse(""), "Inconsistency detected")
      }

      "collect01ElementAdded" - {
        val (doc, both) = mkBoth("<div><button>Submit</button></div>")
        val Right(Some(btn)) = both.collect01("button").zippers
        doc.selectFirst("div").append("<button>Extra</button>")
        val res = btn.dom()
        assert(res.isLeft)
        assertContains(res.left.getOrElse(""), "Expected [0,1] results, not 2.")
      }

      "collect01ToCollect0nFailsWhenInvalid" - {
        val (_, both) = mkBoth("<div><button>Cancel</button><button>Submit</button></div>")
        val res = both.collect01("button").collect0n.zippers
        assert(res.isLeft)
        assertContains(res.left.getOrElse(""), "Expected [0,1] results, not 2.")
      }
    }

    "fastAndSlowSelectedOption" - {
      type E[A] = Either[String, A]
      implicit def errorHandler: ErrorHandler[E] = ErrorHandler.ReturnEither

      "desyncOptionAddedAndSelected" - {
        val html = "<select><option>A</option><option>B</option></select>"
        val doc = Jsoup.parse(html)
        val slow = DomZipperJsoup.failToEither(doc)
        val fast = DomZipperJsoup.failToEither.parseHtml(slow.outerHTML)
        val both = DomZippersFastAndSlow[E, DomZipperJsoupF, JsoupElement, JsoupElement, DomZipperJsoupF, JsoupElement, JsoupElement](fast, slow)
        doc.selectFirst("select").append("<option selected>C</option>")
        val res = both("select").flatMap(_.selectedOption)
        assert(res.isLeft)
        assertContains(res.left.getOrElse(""), "Inconsistency detected")
      }

      "desyncNonEqualExtract" - {
        val html = "<select><option>A</option><option selected>B</option></select>"
        val doc = Jsoup.parse(html)
        val slow = DomZipperJsoup.failToEither(doc).map(e => () => e)
        val fast = DomZipperJsoup.failToEither.parseHtml(slow.outerHTML)
        val both = DomZippersFastAndSlow[E, DomZipperJsoupF, JsoupElement, JsoupElement, DomZipperJsoupF, JsoupElement, () => JsoupElement](fast, slow)
        val res = both("select").flatMap(_.selectedOption)
        assert(res.isLeft)
        assertContains(res.left.getOrElse(""), "Inconsistency detected")
      }

      "noRedundantSlowQueryOnDom" - {
        val html = "<select><option selected>A</option><option id='b'>B</option></select>"
        val (fast, fastQueries) = mkProbeSelect[E](html, capableSelected = false, liveSel = None)
        val (slow, slowQueries) = mkProbeSelect[E](html, capableSelected = true, liveSel = Some("#b"))
        val both = DomZippersFastAndSlow[E, ProbeZipper, JsoupElement, JsoupElement, ProbeZipper, JsoupElement, JsoupElement](fast, slow)

        val Right(col) = both.selectedOption
        val Right(Some(opt)) = col.zippers
        assertEq(opt.innerText, "B")
        assertEq(fastQueries.toVector, Vector("option"))
        assertEq(slowQueries.toVector, Vector("option:checked", "option"))

        slowQueries.clear()
        val Right(domEl) = opt.dom()
        assertEq(domEl.innerText, "B")
        assertEq(slowQueries.toVector, Vector.empty[String])
      }

      "noneDoesNotQueryFast" - {
        val html = "<select><option>A</option><option>B</option></select>"
        val (fast, fastQueries) = mkProbeSelect[E](html, capableSelected = false, liveSel = None)
        val (slow, slowQueries) = mkProbeSelect[E](html, capableSelected = true, liveSel = None)
        val both = DomZippersFastAndSlow[E, ProbeZipper, JsoupElement, JsoupElement, ProbeZipper, JsoupElement, JsoupElement](fast, slow)

        val Right(col) = both.selectedOption
        val Right(opt) = col.zippers
        assertEq(opt.map(_.innerText), None)
        assertEq(fastQueries.toVector, Vector.empty[String])
        assertEq(slowQueries.toVector, Vector("option:checked"))
      }
    }

    "html" - {
      val h = DomZipperJsoup.parseHtml(htmlSource)
      assertEq(h.tagName, "html")
      assertEq(h.child("body").tagName, "body")
    }

    "body" - {
      val b = DomZipperJsoup.body(Jsoup.parse(htmlSource))
      assertEq(b.tagName, "body")
      assertEq(b.children1n.map(_.tagName), Vector("form"))
    }

    "htmlScrubNotAppliedRedundantly" - {
      val expectedOuter =
        """<!--s--><html>
          | <head></head>
          | <body>
          |  <div>
          |   <span>hello</span>
          |  </div>
          | </body>
          |</html>""".stripMargin

      val expectedInner =
        """<!--s--><head></head>
          |<body>
          | <div>
          |  <span>hello</span>
          | </div>
          |</body>""".stripMargin

      "jsoup" - {
        var outerRuns = 0
        val scrubOuter = HtmlScrub { s =>
          outerRuns += 1
          s"<!--s-->$s"
        }
        val zOuter = DomZipperJsoup.parseHtml("<div><span>hello</span></div>")(scrubOuter)

        "outerHTML" - {
          val html = zOuter.outerHTML
          assertEq("outerHTML scrub invocation count", outerRuns, 1)
          assertEq("outerHTML output", html, expectedOuter)
        }

        var innerRuns = 0
        val scrubInner = HtmlScrub { s =>
          innerRuns += 1
          s"<!--s-->$s"
        }
        val zInner = DomZipperJsoup.parseHtml("<div><span>hello</span></div>")(scrubInner)

        "innerHTML" - {
          val html = zInner.innerHTML
          assertEq("innerHTML scrub invocation count", innerRuns, 1)
          assertEq("innerHTML output", html, expectedInner)
        }
      }

      "fastAndSlow" - {
        implicit val errorHandler: ErrorHandler[ErrorHandler.Id] = ErrorHandler.Throw

        var outerRuns = 0
        val scrubOuter = HtmlScrub { s =>
          outerRuns += 1
          s"<!--s-->$s"
        }
        val fastOuter = DomZipperJsoup.parseHtml("<div><span>hello</span></div>")(scrubOuter)
        val slowOuter = DomZipperJsoup.parseHtml("<div><span>hello</span></div>")(scrubOuter)
        val bothOuter = DomZippersFastAndSlow[ErrorHandler.Id, DomZipperJsoupF, JsoupElement, JsoupElement, DomZipperJsoupF, JsoupElement, JsoupElement](fastOuter, slowOuter)

        "outerHTML" - {
          val html = bothOuter.outerHTML
          assertEq("both.outerHTML scrub invocation count", outerRuns, 1)
          assertEq("both.outerHTML output", html, expectedOuter)
        }

        var innerRuns = 0
        val scrubInner = HtmlScrub { s =>
          innerRuns += 1
          s"<!--s-->$s"
        }
        val fastInner = DomZipperJsoup.parseHtml("<div><span>hello</span></div>")(scrubInner)
        val slowInner = DomZipperJsoup.parseHtml("<div><span>hello</span></div>")(scrubInner)
        val bothInner = DomZippersFastAndSlow[ErrorHandler.Id, DomZipperJsoupF, JsoupElement, JsoupElement, DomZipperJsoupF, JsoupElement, JsoupElement](fastInner, slowInner)

        "innerHTML" - {
          val html = bothInner.innerHTML
          assertEq("both.innerHTML scrub invocation count", innerRuns, 1)
          assertEq("both.innerHTML output", html, expectedInner)
        }
      }
    }

    "jsoupElement" - {
      final class ProbeElement extends org.jsoup.nodes.Element("span") {
        def hasAttrs: Boolean = hasAttributes()
      }

      "attrDoesNotAllocateAttributes" - {
        val raw = new ProbeElement
        val el = JsoupElement(raw)
        assert(!raw.hasAttrs)
        assertEq(el.attr("id"), None)
        assert(!raw.hasAttrs)
      }

      "attrCaseInsensitive" - {
        assertEq(name.dom.attr("VALUE"), Some("Bob Loblaw"))
        assertEq(name.dom.attr("nonexistent"), None)
      }

      "isSelectedDoesNotAllocateAttributes" - {
        val raw = new ProbeElement
        val el = JsoupElement(raw)
        assert(!raw.hasAttrs)
        assertEq(el.isSelected, false)
        assert(!raw.hasAttrs)
      }

      "isSelectedTrue" - {
        assertEq($("input[type=checkbox]", 1 of 2).dom.isSelected, true)
        assertEq($("input[type=checkbox]", 2 of 2).dom.isSelected, false)
      }

      "selectChildrenImmediateOnly" - {
        val form = $("form").dom
        assertEq(form.selectChildren("h3").map(_.innerText), Vector("HI"))
        assert(form.selectChildren("input").isEmpty)
        assertEq(form.selectChildren("div").size, 3)
      }

      "matchesDetached" - {
        val detached = JsoupElement(Jsoup.parse("<div class='a'><span id='s'></span></div>").selectFirst("span"))
        assert(detached.matches("span"))
        assert(detached.matches("div.a > span#s"))
        assert(!detached.matches("p"))
      }
    }

    "domCollection" - {
      def assertLeftContains(res: Either[String, Any], substr: String): Unit = {
        assert(res.isLeft)
        assertContains(res.left.getOrElse(""), substr)
      }

      "collect01HeadValidates" - {
        assertLeftContains($("form")("select", 2 of 2).failToEither.collect01("option").head, "Expected [0,1] results, not 2.")
      }

      "collect01LastValidates" - {
        assertLeftContains($("form")("select", 2 of 2).failToEither.collect01("option").last, "Expected [0,1] results, not 2.")
      }

      "collect01SingletonValidates" - {
        assertLeftContains($("form")("select", 2 of 2).failToEither.collect01("option").singleton, "Expected [0,1] results, not 2.")
      }

      "collect1nHeadValidates" - {
        assertLeftContains($("form").failToEither.collect1n("pre").head, "Expected [1,n] results, not 0.")
      }

      "collect1nLastValidates" - {
        assertLeftContains($("form").failToEither.collect1n("pre").last, "Expected [1,n] results, not 0.")
      }

      "collect1nSingletonValidates" - {
        assertLeftContains($("form").failToEither.collect1n("pre").singleton, "Expected [1,n] results, not 0.")
      }

      "collect01SingleSuccess" - {
        val col = $("form").failToEither.collect01("> h3")
        assertEq(col.head.map(_.innerText).toOption, Some("HI"))
        assertEq(col.last.map(_.innerText).toOption, Some("HI"))
        assertEq(col.singleton.map(_.innerText).toOption, Some("HI"))
      }

      "filterLazy" - {
        var calls = 0
        val col = $("form").collect0n("option").filter { _ => calls += 1; true }.filter(_.getAttribute("value").isDefined)
        assertEq(calls, 0)
        assertEq(col.size, 6)
        assertEq(calls, 6)
      }

      "mapValidatesBeforeApplyingFn" - {
        var calls = 0
        val res = $("form")("select", 2 of 2).failToEither.collect01("option").map { z =>
          calls += 1
          z.innerText
        }
        assertLeftContains(res, "Expected [0,1] results, not 2.")
        assertEq(calls, 0)
      }

      "mapDoesNotThrowBeforeValidatingCardinality" - {
        val res = $("form")("select", 2 of 2).failToEither.collect01("option").map[String](_ =>
          throw new RuntimeException("boom")
        )
        assertLeftContains(res, "Expected [0,1] results, not 2.")
      }

      "mapWithPrevCheckValidatesBeforeApplyingFn" - {
        var calls = 0
        val res = $("form")("select", 2 of 2).failToEither.collect1n("option").collect01.map { z =>
          calls += 1
          z.innerText
        }
        assertLeftContains(res, "Expected [0,1] results, not 2.")
        assertEq(calls, 0)
      }

      "mapDomsValidatesBeforeApplyingFn" - {
        var calls = 0
        val res = $("form")("select", 2 of 2).failToEither.collect01("option").mapDoms { d =>
          calls += 1
          d.innerText
        }
        assertLeftContains(res, "Expected [0,1] results, not 2.")
        assertEq(calls, 0)
      }

      "mapAndTraverseDomsAndExtracts" - {
        val sel = $("form")("select", 2 of 2).failToEither
        val col = sel.collect1n("option")
        assertEq(col.mapDoms(_.attr("value")).toOption, Some(Vector(Some("a"), Some("b"))))
        assertEq(col.traverseDoms(d => Right(d.innerText)).toOption, Some(Vector("A", "B")))
        assertEq(col.mapExtracts(_.innerText).toOption, Some(Vector("A", "B")))
        assertEq(col.traverseExtracts(d => Right(d.innerText)).toOption, Some(Vector("A", "B")))
        assertLeftContains(sel.collect01("option").mapDoms(_.innerText), "Expected [0,1] results, not 2.")
      }

      "containerConversions" - {
        val sel = $("form")("select", 2 of 2).failToEither

        "collect01ToCollect0nFailsWhenInvalid" - {
          assertLeftContains(sel.collect01("option").collect0n.zippers, "Expected [0,1] results, not 2.")
        }

        "collect01ToCollect0nToCollect1nFailsWhenInvalid" - {
          assertLeftContains(sel.collect01("option").collect0n.collect1n.zippers, "Expected [0,1] results, not 2.")
        }

        "collect1nToCollect0nFailsWhenEmpty" - {
          assertLeftContains($("form").failToEither.collect1n("pre").collect0n.zippers, "Expected [1,n] results, not 0.")
        }

        "collect1nFilterToCollect01Valid" - {
          assertEq(sel.collect1n("option").filter(_.innerText == "B").collect01.zippers.map(_.map(_.innerText)).toOption, Some(Some("B")))
          assertEq(sel.collect1n("option").filter(_.innerText == "Z").collect01.zippers.map(_.map(_.innerText)).toOption, Some(None))
        }

        "collect0nToCollect1nValid" - {
          assertEq(sel.collect0n("option").collect1n.zippers.map(_.map(_.innerText)).toOption, Some(Vector("A", "B")))
        }
      }
    }

    "enrichErrOnFailures" - {
      "needAttribute" - {
        val Left(err) = $("form").failToEither.needAttribute("nonexistent")
        assertContains(err, "DESC:")
        assertContains(err, "HTML:")
        err
      }

      "parent" - {
        val Left(err) = $.failToEither.parent
        assertContains(err, "DESC:")
        assertContains(err, "HTML:")
        err
      }
    }

    "applyWithPredicate" -
      assertEq($("h3", _.innerText == "HI").outerHTML, "<h3>HI</h3>")

    "find" -
      assertEq($.find("h3", _.innerText == "HI").map(_.outerHTML), Some("<h3>HI</h3>"))

    "htmlParentIsNone" - {
      val html = DomZipperJsoup.failToOption.parseHtml("<div>hi</div>")
      assert(html.parent.isEmpty)
      val body = DomZipperJsoup.failToOption.parseBody("<div>hi</div>")
      assertEq(body.parent.map(_.tagName), Some("html"))
    }

    "matchesInvalidSelector" - {
      assertEq($("form").failToOption.matches("form"), Some(true))
      assertEq($("form").failToOption.matches("div >"), None)
      assert($("form").failToEither.matches("div >").isLeft)
    }

    "parseBody" - {
      "preservesLeadingHeadTags" - {
        val z = DomZipperJsoup.parseBody("<style>.a{}</style><script>1</script><div>hi</div>")
        assert(z.exists("style"))
        assert(z.exists("script"))
        assertEq(z.apply("div").innerText, "hi")
      }

      "bodyTagInput" - {
        val z = DomZipperJsoup.parseBody("""<body class="main"><style>.a{}</style><div>hi</div></body>""")
        assertEq(z.classes, Set("main"))
        assert(z.exists("style"))
        assertEq(z.apply("div").innerText, "hi")
      }

      "customBodyPrefixedTag" - {
        val z = DomZipperJsoup.parseBody("<body-widget>hi</body-widget>")
        assertEq(z.apply("body-widget").innerText, "hi")
      }
    }

    "existsShortCircuits" - {
      val z = DomZipperJsoup.parseBody("<ul><li>a</li><li>b</li><li>c</li></ul>")
      var checks = 0
      val found = z.exists("li", el => { checks += 1; el.innerText == "a" })
      assert(found)
      assertEq(checks, 1)
    }

    "slowOnlyNoDuplicateQueries" - {
      implicit val eh: ErrorHandler[ErrorHandler.Id] = ErrorHandler.Throw

      def mkProbe(html: String) = {
        val queries = ListBuffer.empty[String]
        implicit val eng: DomZipper.CssSelEngine[JsoupElement, JsoupElement] =
          DomZipper.CssSelEngine { (css, parent) =>
            queries += css
            parent.select(css)
          }
        val el = Jsoup.parse(s"<html><body>$html</body></html>").selectFirst("body")
        val z = new ProbeZipper[ErrorHandler.Id, JsoupElement](
          DomZipperBase.Layers init Layer("body", "", JsoupElement(el)),
          _.latest.dom,
          capableSelected = true)
        (z, queries)
      }

      "direct" - {
        val (probe, queries) = mkProbe("<div><ul><li>a</li><li>b</li></ul></div>")
        val slow = DomZippersFastAndSlow.slowOnly[ErrorHandler.Id, ProbeZipper, JsoupElement, JsoupElement](probe)
        val div = slow("div")
        val items = div.collect0n("li").zippers
        assertEq(items.map(_.dom().innerText), Vector("a", "b"))
        assertEq(queries.toList, List("div", "li"))
      }

      "viaBothSlowOnly" - {
        val html = "<div><ul><li>a</li><li>b</li></ul></div>"
        val fast = DomZipperJsoup.parseBody(html)
        val (probe, queries) = mkProbe(html)
        val both = DomZippersFastAndSlow[ErrorHandler.Id, DomZipperJsoupF, JsoupElement, JsoupElement, ProbeZipper, JsoupElement, JsoupElement](fast, probe)
        val slow = both.slowOnly()
        val div = slow("div")
        val items = div.collect0n("li").zippers
        assertEq(items.map(_.dom().innerText), Vector("a", "b"))
        assertEq(queries.toList, List("div", "li"))
      }

      "failToOptionAndEither" - {
        val html = "<div><span>hi</span></div>"
        val fast = DomZipperJsoup.parseBody(html)
        val (probe, queries) = mkProbe(html)
        val both = DomZippersFastAndSlow[ErrorHandler.Id, DomZipperJsoupF, JsoupElement, JsoupElement, ProbeZipper, JsoupElement, JsoupElement](fast, probe)

        assert(both.failToOption("missing").isEmpty)
        assert(both.failToEither("missing").isLeft)
        assertEq(both.failToOption("span").map(_.dom().innerText), Some("hi"))
        assert(both.failToOption.selectedOption.isEmpty)

        queries.clear()
        val slowOpt = both.slowOnly().failToOption
        assert(slowOpt("missing").isEmpty)
        assertEq(slowOpt("span").map(_.dom().innerText), Some("hi"))
        assertEq(queries.toList, List("missing", "span"))
      }
    }

    "disabledAndEnabled" - {
      val z = DomZipperJsoup.parseBody(
        """<form>
          |  <input id="e1" type="text">
          |  <input id="d1" type="text" disabled>
          |  <button id="e2">Go</button>
          |  <button id="d2" disabled="disabled">Stop</button>
          |  <fieldset disabled>
          |    <legend><input id="fs-legend" type="text"></legend>
          |    <input id="fs-dis" type="text">
          |  </fieldset>
          |  <div id="aria-tb" role="textbox">ok</div>
          |  <div id="aria-tb-dis" role="textbox" aria-disabled="true">dis</div>
          |  <div id="aria-ancestor" aria-disabled="true"><button id="aria-child-btn">Child</button></div>
          |  <div id="plain-aria-dis" aria-disabled="true">plain</div>
          |</form>""".stripMargin)

      "input" - {
        assertEq(z("#e1").disabled, false)
        assertEq(z("#e1").enabled, true)
        assertEq(z("#d1").disabled, true)
        assertEq(z("#d1").enabled, false)
      }
      "button" - {
        assertEq(z("#e2").disabled, false)
        assertEq(z("#e2").enabled, true)
        assertEq(z("#d2").disabled, true)
        assertEq(z("#d2").enabled, false)
      }
      "fieldsetDisabled" - {
        assertEq(z("#fs-dis").disabled, true)
        assertEq(z("#fs-dis").enabled, false)
        assertEq(z("#fs-legend").disabled, false)
        assertEq(z("#fs-legend").enabled, true)
      }
      "ariaRole" - {
        assertEq(z("#aria-tb").disabled, false)
        assertEq(z("#aria-tb").enabled, true)
        assertEq(z("#aria-tb-dis").disabled, true)
        assertEq(z("#aria-tb-dis").enabled, false)
      }
      "ariaAncestor" - {
        assertEq(z("#aria-child-btn").disabled, true)
        assertEq(z("#aria-child-btn").enabled, false)
      }
      "plainElement" - {
        assertEq(z("#plain-aria-dis").disabled, false)
        assertEq(z("#plain-aria-dis").enabled, true)
        assertEq(z("form").disabled, false)
        assertEq(z("form").enabled, true)
      }
    }

    "readOnly" - {
      val z = DomZipperJsoup.parseBody(
        """<form>
          |  <input id="e1" type="text">
          |  <input id="r1" type="text" readonly>
          |  <input id="r2" type="text" readonly="readonly">
          |  <textarea id="t1">hello</textarea>
          |  <textarea id="t2" readonly>fixed</textarea>
          |  <select id="s1"><option>a</option></select>
          |  <button id="b1">Go</button>
          |  <div id="d1">text</div>
          |</form>""".stripMargin)
      assertEq(z("#e1").readOnly, false)
      assertEq(z("#r1").readOnly, true)
      assertEq(z("#r2").readOnly, true)
      assertEq(z("#t1").readOnly, false)
      assertEq(z("#t2").readOnly, true)
      assert(z("form").failToOption.readOnly.isEmpty)
      assert(z("#s1").failToOption.readOnly.isEmpty)
      assert(z("#b1").failToOption.readOnly.isEmpty)
      assert(z("#d1").failToOption.readOnly.isEmpty)
      val Left(err) = z("#d1").failToEither.readOnly
      assertContains(err, "DESC:")
      assertContains(err, "HTML:")
      intercept[DomZipperException] {
        z("#d1").readOnly
        ()
      }
      ()
    }

    "editable" - {
      val z = DomZipperJsoup.parseBody(
        """<form>
          |  <input id="i1" type="text">
          |  <input id="i-dis" type="text" disabled>
          |  <input id="i-ro" type="text" readonly>
          |  <textarea id="t1">hello</textarea>
          |  <textarea id="t-dis" disabled>hello</textarea>
          |  <textarea id="t-ro" readonly>fixed</textarea>
          |  <select id="s1"><option>a</option></select>
          |  <select id="s-dis" disabled><option>a</option></select>
          |  <fieldset disabled>
          |    <legend><input id="fs-legend" type="text"></legend>
          |    <input id="fs-dis" type="text">
          |  </fieldset>
          |  <div id="ce-true" contenteditable="true"><span id="ce-child">hi</span></div>
          |  <div id="ce-false" contenteditable="false">no</div>
          |  <div id="ce-aria-dis" contenteditable="true" aria-disabled="true">still editable</div>
          |  <div id="ce-role-dis" contenteditable="true" role="textbox" aria-disabled="true">nope</div>
          |  <div id="aria-tb" role="textbox">ok</div>
          |  <div id="aria-tb-ro" role="textbox" aria-readonly="true">ro</div>
          |  <div id="aria-tb-dis" role="textbox" aria-disabled="true">dis</div>
          |  <button id="b1">Go</button>
          |  <div id="d1">text</div>
          |</form>""".stripMargin)

      "input" - {
        assertEq(z("#i1").editable, true)
        assertEq(z("#i-dis").editable, false)
        assertEq(z("#i-ro").editable, false)
      }
      "textarea" - {
        assertEq(z("#t1").editable, true)
        assertEq(z("#t-dis").editable, false)
        assertEq(z("#t-ro").editable, false)
      }
      "select" - {
        assertEq(z("#s1").editable, true)
        assertEq(z("#s-dis").editable, false)
      }
      "fieldsetDisabled" - {
        assertEq(z("#fs-dis").editable, false)
        assertEq(z("#fs-legend").editable, true)
      }
      "contentEditable" - {
        assertEq(z("#ce-true").editable, true)
        assertEq(z("#ce-child").editable, true)
        assertEq(z("#ce-aria-dis").editable, true)
        assertEq(z("#ce-role-dis").editable, false)
        assert(z("#ce-false").failToOption.editable.isEmpty)
      }
      "ariaRole" - {
        assertEq(z("#aria-tb").editable, true)
        assertEq(z("#aria-tb-ro").editable, false)
        assertEq(z("#aria-tb-dis").editable, false)
      }
      "nonEditable" - {
        assert(z("form").failToOption.editable.isEmpty)
        assert(z("#b1").failToOption.editable.isEmpty)
        assert(z("#d1").failToOption.editable.isEmpty)
        val Left(err) = z("#d1").failToEither.editable
        assertContains(err, "DESC:")
        assertContains(err, "HTML:")
        intercept[DomZipperException] {
          z("#d1").editable
          ()
        }
        ()
      }
    }

    "visibleAndHidden" - {
      val z = DomZipperJsoup.parseBody(
        """<section>
          |  <div id="v-normal">shown</div>
          |  <div id="v-none" style="display: none"><span id="v-none-child">nope</span></div>
          |  <div id="v-important" style="display: none !important">nope</div>
          |  <div id="v-override" style="display: none; display: block">shown</div>
          |  <div id="v-hidden-attr" hidden><span id="v-hidden-attr-child">nope</span></div>
          |  <input id="v-input-hidden" type="hidden" value="secret">
          |  <div id="v-vis-hidden" style="visibility: hidden"><span id="v-vis-child">nope</span><span id="v-vis-override" style="visibility: visible">shown</span></div>
          |  <div id="v-opacity-zero" style="opacity: 0">transparent</div>
          |</section>""".stripMargin)

      "normal" - {
        assertEq(z("#v-normal").visible, true)
        assertEq(z("#v-normal").hidden, false)
      }
      "displayNone" - {
        assertEq(z("#v-none").visible, false)
        assertEq(z("#v-none").hidden, true)
        assertEq(z("#v-none-child").visible, false)
        assertEq(z("#v-none-child").hidden, true)
      }
      "inlineStylePrecedence" - {
        assertEq(z("#v-important").visible, false)
        assertEq(z("#v-override").visible, true)
      }
      "hiddenAttr" - {
        assertEq(z("#v-hidden-attr").visible, false)
        assertEq(z("#v-hidden-attr").hidden, true)
        assertEq(z("#v-hidden-attr-child").visible, false)
      }
      "inputHidden" - {
        assertEq(z("#v-input-hidden").visible, false)
        assertEq(z("#v-input-hidden").hidden, true)
      }
      "visibility" - {
        assertEq(z("#v-vis-hidden").visible, false)
        assertEq(z("#v-vis-child").visible, false)
        assertEq(z("#v-vis-override").visible, true)
        assertEq(z("#v-vis-override").hidden, false)
      }
      "opacityZero" - {
        assertEq(z("#v-opacity-zero").visible, true)
        assertEq(z("#v-opacity-zero").hidden, false)
      }
    }

    "textContent" - {
      val z = DomZipperJsoup.parseBody(
        """<section>
          |  <div id="tc-hidden" style="display: none"><span>nope</span></div>
          |  <div id="tc-ws">  hello   world  <!-- comment --></div>
          |  <div id="tc-style"><style>.a{}</style>hi<!-- c --></div>
          |</section>""".stripMargin)

      "basic" - {
        assertEq($("h3", _.innerText == "HI").textContent, "HI")
        assertEq(name.textContent, "")
      }
      "hiddenElement" - assertEq(z("#tc-hidden").textContent, "nope")
      "preservesWhitespace" - assertEq(z("#tc-ws").textContent, "  hello   world  ")
      "includesStyle" - assertEq(z("#tc-style").textContent, ".a{}hi")
      "textContents" - assertEq($("form").children1n("h3").textContents, Vector("HI"))
    }

    "ariaRole" - {
      val z = DomZipperJsoup.parseBody(
        """<section>
          |  <input id="i-text" type="text">
          |  <input id="i-cb" type="checkbox">
          |  <input id="i-radio" type="radio">
          |  <input id="i-num" type="number">
          |  <input id="i-search" type="search">
          |  <input id="i-hidden" type="hidden">
          |  <textarea id="ta">hi</textarea>
          |  <button id="btn">Go</button>
          |  <select id="sel-single"><option>a</option></select>
          |  <select id="sel-multi" multiple><option>a</option></select>
          |  <h3 id="h">Title</h3>
          |  <a id="link" href="#">Link</a>
          |  <a id="no-href">No href</a>
          |  <nav id="nav"></nav>
          |  <form id="f-plain"></form>
          |  <section id="sec-plain"></section>
          |  <section id="sec-named" aria-label="Details"></section>
          |  <div id="explicit" role="textbox">ok</div>
          |  <div id="r-none" role="none">none</div>
          |  <div id="r-pres" role="presentation">pres</div>
          |  <div id="plain">plain</div>
          |</section>""".stripMargin)

      "implicitFormControls" - {
        assertEq(z("#i-text").ariaRole, Some("textbox"))
        assertEq(z("#i-cb").ariaRole, Some("checkbox"))
        assertEq(z("#i-radio").ariaRole, Some("radio"))
        assertEq(z("#i-num").ariaRole, Some("spinbutton"))
        assertEq(z("#i-search").ariaRole, Some("searchbox"))
        assertEq(z("#i-hidden").ariaRole, None)
        assertEq(z("#ta").ariaRole, Some("textbox"))
        assertEq(z("#btn").ariaRole, Some("button"))
        assertEq(z("#sel-single").ariaRole, Some("combobox"))
        assertEq(z("#sel-multi").ariaRole, Some("listbox"))
      }
      "implicitLandmarksAndElements" - {
        assertEq(z("#h").ariaRole, Some("heading"))
        assertEq(z("#link").ariaRole, Some("link"))
        assertEq(z("#no-href").ariaRole, None)
        assertEq(z("#nav").ariaRole, Some("navigation"))
        assertEq(z("#f-plain").ariaRole, Some("form"))
        assertEq(z("#sec-plain").ariaRole, None)
        assertEq(z("#sec-named").ariaRole, Some("region"))
      }
      "explicit" - {
        assertEq(z("#explicit").ariaRole, Some("textbox"))
        assertEq(z("#r-none").ariaRole, None)
        assertEq(z("#r-pres").ariaRole, None)
      }
      "generic" - {
        assertEq(z("#plain").ariaRole, None)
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

    "childrenCommaAndContainers" - {
      assertEq($("form").children0n("select, h3").map(_.tagName.toLowerCase), Vector("select", "select", "h3"))
      assertEq($("form").children01("h3").map(_.innerText), Some("HI"))
      assertEq($("form").children01("pre").map(_.innerText), None)
      assert($("form").failToOption.children01("select").zippers.isEmpty)
      assertEq($("form").children0n("pre").size, 0)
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

    "classesMultilineWhitespace" - {
      val z = DomZipperJsoup.parseBody("""<div class="alpha&#10;  beta&#9;gamma">x</div>""")
      assertEq(z("div").classes, Set("alpha", "beta", "gamma"))
    }

    "scrubHtmlMethod" - {
      val z = DomZipperJsoup.parseBody("<div>hello</div>").scrubHtml(_.replace("hello", "world"))
      assertEq(z("div").outerHTML, "<div>world</div>")
    }

    "storeAndComonadOps" - {
      val mapped = name.map(_.innerText)
      assertEq(mapped.extract, "")
      val z = $("h3", _.innerText == "HI")
      val m = z.map(_.innerText)
      assertEq(m.extract, "HI")
      assertEq(m.map(_.toLowerCase).extract, "hi")
      assertEq(m.unmap.extract.innerText, "HI")
      assertEq(z.extend(_.tagName).extract, "h3")
      assertEq(z.duplicate.extract.innerText, "HI")
      val prepared = z.prepare(_.innerText)
      assertEq(prepared(), "HI")
    }

    "ensureConsistency" - {
      val doc = Jsoup.parse("<div><h3>Before</h3></div>")
      val z = DomZipperJsoup.failToOption(doc)
      assertEq(z.ensureConsistency(_.innerText), Some("Before"))
      val failed = z.ensureConsistency { d =>
        doc.selectFirst("h3").text("After")
        d.innerText
      }
      assertEq(failed, None)
    }

    "throwErrors" - {
      val z = $.failToOption.throwErrors
      intercept[DomZipperException] {
        z("nonexistent")
        ()
      }
      ()
    }

  }

}

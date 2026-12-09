package teststate.domzipper

import cats.instances.boolean._
import cats.instances.int._
import cats.instances.option._
import cats.instances.set._
import cats.instances.string._
import cats.instances.vector._
import japgolly.microlibs.testutil.TestUtil._
import org.scalajs.dom
import teststate.domzipper.sizzle.Exports._
import utest._

object DomZipperJsTest extends TestSuite {

  private def body =
    """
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
    """.stripMargin.trim

  lazy val $ : DomZipperJs = {
    val div = dom.document.createElement("div")
    div.innerHTML = body
    dom.document.body.appendChild(div)
    DomZipperJs(div.asInstanceOf[dom.html.Element])
  }

  def name = $("#name")
  def nameLabelHtml = """<label for="name">Name:</label>"""
  def nameInputHtml = """<input type="text" id="name" name="user_name" value="Bob Loblaw" class=" a b  c ">"""
  def checkboxes = $.collect0n("input[type=checkbox]")

  override def tests = Tests {

    "outerHTML" - assertEq(name.outerHTML, nameInputHtml)

    "innerHTML" - assertEq($("div.name").innerHTML.split("\n").map(_.trim).mkString, nameLabelHtml + nameInputHtml)

    "innerText" - assertEq($("div.name").innerText, "Name:")

    "value" - {
      def mkEl(html: String): dom.Element = {
        val div = dom.document.createElement("div")
        div.innerHTML = html
        div.firstElementChild
      }

      "input" - assertEq(name.value, "Bob Loblaw")

      "li" - {
        assertEq(DomZipperJs(mkEl("""<li value="3">Three</li>""")).value, "3")
        assertEq(DomZipperJs(mkEl("<li>Zero</li>")).value, "0")
        assertEq(DomZipperJs.failToOption(mkEl("""<li value="3">Three</li>""")).value, Some("3"))
      }

      "progress" - {
        assertEq(DomZipperJs(mkEl("""<progress value="50" max="100"></progress>""")).value, "50")
      }

      "meter" - {
        assertEq(DomZipperJs(mkEl("""<meter value="0.5"></meter>""")).value, "0.5")
      }
    }

    "checkedT" - assertEq($("input[type=checkbox]", 1 of 2).checked, true)
    "checkedF" - assertEq($("input[type=checkbox]", 2 of 2).checked, false)

    "collect" - {
      assertEq(checkboxes.size, 2)
      assertEq(checkboxes.map(_.checked), Vector(true, false))
    }

    "classes" - {
      "none" - assertEq($("form").classes, Set.empty[String])
      "some" - assertEq(name.classes, Set("a", "b", "c"))
      "svg" - {
        val svg = dom.document.createElementNS("http://www.w3.org/2000/svg", "svg")
        svg.setAttribute("class", "icon active")
        assertEq(DomZipperJs(svg).classes, Set("icon", "active"))
      }
    }

    "dynamicMethod" - {
      "nullReturnsNone" - assertEq(name.dynamicMethod[String](_ => null), None)
      "undefinedReturnsNone" - assertEq(name.dynamicMethod[String](_.nonExistentProp), None)
      "defined" - {
        assertEq(name.dynamicMethod[String](_.value), Some("Bob Loblaw"))
        assertEq(name.dynamicMethod[Boolean](_.disabled), Some(false))
      }
      "valueWithNullFailsCleanly" - {
        val el = dom.document.createElement("div")
        el.asInstanceOf[scala.scalajs.js.Dynamic].value = null
        assertEq(DomZipperJs.failToOption(el).value, None)
      }
    }

    "selectedOption" - {
      def mkSelect(html: String): (dom.html.Select, DomZipperJs) = {
        val div = dom.document.createElement("div")
        div.innerHTML = html
        val sel = div.firstElementChild.asInstanceOf[dom.html.Select]
        (sel, DomZipperJs(sel))
      }

      "nonSelect" - assertEq($.failToOption.selectedOption.map(_ => ()), None)
      "some" - assertEq($("select", 1 of 2).selectedOptionText, Some("Saab"))
      "default" - assertEq($("select", 2 of 2).selectedOptionText, Some("A"))
      "noSelection" - {
        val (sel, z) = mkSelect("<select><option>A</option><option>B</option></select>")
        sel.selectedIndex = -1
        assertEq(z.selectedOptionText, None)
      }
      "sizeGt1NoSelected" - {
        val (_, z) = mkSelect("""<select size="3"><option>A</option><option>B</option></select>""")
        assertEq(z.selectedOptionText, None)
      }
      "allDisabled" - {
        val (_, z) = mkSelect("<select><option disabled>A</option><option disabled>B</option></select>")
        assertEq(z.selectedOptionText, None)
      }
      "slowOnlyLive" - {
        val (sel, z) = mkSelect("<select><option selected>A</option><option>B</option></select>")
        sel.selectedIndex = 1
        val slow = DomZippersFastAndSlow.slowOnly[ErrorHandler.Id, DomZipperJsF, dom.Element, dom.Element](z)(ErrorHandler.Throw)
        assertEq(slow.selectedOptionText, Some("B"))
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
        Vector("div", "select", "select", "div", "h3", "div"))

      "sel" - assertEq($("form").children1n("h3").innerTexts, Vector("HI"))
    }

    "parentAndChild" - {
      val c = $("form").child("div", 3 of 3)("h3")
      assertEq(c.outerHTML, "<h3>EH?</h3>")
      assertEq(c.parent.outerHTML, "<div><h3>EH?</h3></div>")
      assertEq(c.parent.child().outerHTML, "<h3>EH?</h3>")
    }

    "enrichErrOnFailures" - {
      "needAttribute" - {
        val Left(err) = $("form").failToEither.needAttribute("nonexistent")
        assertContains(err, "DESC:")
        assertContains(err, "HTML:")
      }

      "checked" - {
        val Left(err) = $("form").failToEither.checked
        assertContains(err, "DESC:")
        assertContains(err, "HTML:")
      }

      "value" - {
        val Left(err) = $("form").failToEither.value
        assertContains(err, "DESC:")
        assertContains(err, "HTML:")
      }

      "parent" - {
        val Left(err) = DomZipperJs.failToEither(dom.document.createElement("div")).parent
        assertContains(err, "DESC:")
        assertContains(err, "HTML:")
      }

      "domAs" - {
        val Left(err) = $("form").failToEither.domAsInput
        assertContains(err, "DESC:")
        assertContains(err, "HTML:")
      }

      "domsAs" - {
        val Left(err) = $.failToEither.collect1n("form").domsAsInput
        assertContains(err, "DESC:")
        assertContains(err, "HTML:")
        err
      }
    }

    "addStyleTag" - {
      "withHead" - {
        val doc = dom.document.implementation.createHTMLDocument("test")
        doc.addStyleTag("body { color: red; }")
        val head = doc.getElementsByTagName("head")(0)
        assertEq(head.getElementsByTagName("style").length, 1)
        assertEq(head.getElementsByTagName("style")(0).textContent, "body { color: red; }")
      }

      "withoutHead" - {
        val doc = dom.document.implementation.createHTMLDocument("test")
        val head = doc.getElementsByTagName("head")(0)
        val _ = head.parentNode.removeChild(head)
        doc.addStyleTag("body { color: blue; }")
        assertEq(doc.documentElement.getElementsByTagName("style").length, 1)
        assertEq(doc.documentElement.getElementsByTagName("style")(0).textContent, "body { color: blue; }")
      }
    }

    "matchesInvalidSelector" - {
      assertEq($("form").failToOption.matches("form"), Some(true))
      assertEq($("form").failToOption.matches("div >"), None)
      assert($("form").failToEither.matches("div >").isLeft)
    }

    "disabledAndEnabled" - {
      def mkZipper() = {
        val div = dom.document.createElement("div")
        div.innerHTML =
          """<form>
            |  <input id="e1" type="text">
            |  <input id="d1" type="text" disabled>
            |  <button id="b1">Go</button>
            |  <button id="b2" disabled>Stop</button>
            |  <fieldset disabled>
            |    <legend><input id="fs-legend" type="text"></legend>
            |    <input id="fs-dis" type="text">
            |  </fieldset>
            |  <div id="aria-tb" role="textbox">ok</div>
            |  <div id="aria-tb-dis" role="textbox" aria-disabled="true">dis</div>
            |  <div id="aria-ancestor" aria-disabled="true"><button id="aria-child-btn">Child</button></div>
            |  <div id="plain-aria-dis" aria-disabled="true">plain</div>
            |</form>""".stripMargin
        DomZipperJs(div)
      }

      "input" - {
        val z = mkZipper()
        assertEq(z("#e1").disabled, false)
        assertEq(z("#e1").enabled, true)
        assertEq(z("#d1").disabled, true)
        assertEq(z("#d1").enabled, false)
      }
      "button" - {
        val z = mkZipper()
        assertEq(z("#b1").disabled, false)
        assertEq(z("#b1").enabled, true)
        assertEq(z("#b2").disabled, true)
        assertEq(z("#b2").enabled, false)
      }
      "fieldsetDisabled" - {
        val z = mkZipper()
        assertEq(z("#fs-dis").disabled, true)
        assertEq(z("#fs-dis").enabled, false)
        assertEq(z("#fs-legend").disabled, false)
        assertEq(z("#fs-legend").enabled, true)
      }
      "ariaRole" - {
        val z = mkZipper()
        assertEq(z("#aria-tb").disabled, false)
        assertEq(z("#aria-tb").enabled, true)
        assertEq(z("#aria-tb-dis").disabled, true)
        assertEq(z("#aria-tb-dis").enabled, false)
      }
      "ariaAncestor" - {
        val z = mkZipper()
        assertEq(z("#aria-child-btn").disabled, true)
        assertEq(z("#aria-child-btn").enabled, false)
      }
      "plainElement" - {
        val z = mkZipper()
        assertEq(z("#plain-aria-dis").disabled, false)
        assertEq(z("#plain-aria-dis").enabled, true)
        assertEq(z.disabled, false)
        assertEq(z.enabled, true)
      }
      "live" - {
        val z = mkZipper()
        z("#e1").domAsInput.disabled = true
        assertEq(z("#e1").disabled, true)
        assertEq(z("#e1").enabled, false)
      }
    }

    "readOnly" - {
      val div = dom.document.createElement("div")
      div.innerHTML =
        """<form>
          |  <input id="e1" type="text">
          |  <input id="r1" type="text" readonly>
          |  <input id="r2" type="text" readonly="readonly">
          |  <textarea id="t1">hello</textarea>
          |  <textarea id="t2" readonly>fixed</textarea>
          |  <select id="s1"><option>a</option></select>
          |  <button id="b1">Go</button>
          |</form>""".stripMargin
      val z = DomZipperJs(div)
      assertEq(z("#e1").readOnly, false)
      assertEq(z("#r1").readOnly, true)
      assertEq(z("#r2").readOnly, true)
      assertEq(z("#t1").readOnly, false)
      assertEq(z("#t2").readOnly, true)

      // Live mutation
      z("#e1").domAsInput.readOnly = true
      assertEq(z("#e1").readOnly, true)
      z("#t1").domAsTextArea.readOnly = true
      assertEq(z("#t1").readOnly, true)
      z("#t2").domAsTextArea.readOnly = false
      assertEq(z("#t2").readOnly, false)

      // Non-readonly elements fail cleanly via ErrorHandler
      assertEq(z.failToOption.readOnly, None)
      assertEq(z("form").failToOption.readOnly, None)
      assertEq(z("#s1").failToOption.readOnly, None)
      assertEq(z("#b1").failToOption.readOnly, None)
      val Left(err) = z("form").failToEither.readOnly
      assertContains(err, "DESC:")
      assertContains(err, "HTML:")
      intercept[DomZipperException] {
        z("form").readOnly
        ()
      }
      ()
    }

    "editable" - {
      def mkZipper() = {
        val div = dom.document.createElement("div")
        div.innerHTML =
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
            |</form>""".stripMargin
        DomZipperJs(div)
      }

      "input" - {
        val z = mkZipper()
        assertEq(z("#i1").editable, true)
        assertEq(z("#i-dis").editable, false)
        assertEq(z("#i-ro").editable, false)
      }
      "textarea" - {
        val z = mkZipper()
        assertEq(z("#t1").editable, true)
        assertEq(z("#t-dis").editable, false)
        assertEq(z("#t-ro").editable, false)
      }
      "select" - {
        val z = mkZipper()
        assertEq(z("#s1").editable, true)
        assertEq(z("#s-dis").editable, false)
      }
      "fieldsetDisabled" - {
        val z = mkZipper()
        assertEq(z("#fs-dis").editable, false)
        assertEq(z("#fs-legend").editable, true)
      }
      "contentEditable" - {
        val z = mkZipper()
        assertEq(z("#ce-true").editable, true)
        assertEq(z("#ce-child").editable, true)
        assertEq(z("#ce-aria-dis").editable, true)
        assertEq(z("#ce-role-dis").editable, false)
        assertEq(z("#ce-false").failToOption.editable, None)
      }
      "ariaRole" - {
        val z = mkZipper()
        assertEq(z("#aria-tb").editable, true)
        assertEq(z("#aria-tb-ro").editable, false)
        assertEq(z("#aria-tb-dis").editable, false)
      }
      "live" - {
        val z = mkZipper()
        assertEq(z("#i1").editable, true)
        z("#i1").domAsInput.disabled = true
        assertEq(z("#i1").editable, false)
        z("#i1").domAsInput.disabled = false
        z("#i1").domAsInput.readOnly = true
        assertEq(z("#i1").editable, false)
      }
      "nonEditable" - {
        val z = mkZipper()
        assertEq(z("form").failToOption.editable, None)
        assertEq(z("#b1").failToOption.editable, None)
        assertEq(z("#d1").failToOption.editable, None)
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
      def withMounted[A](f: DomZipperJs => A): A = {
        val container = dom.document.createElement("div")
        container.innerHTML =
          """<style>.js-css-hidden { display: none; }</style>
            |<div id="v-normal">shown</div>
            |<div id="v-none" style="display: none"><span id="v-none-child">nope</span></div>
            |<div id="v-css-hidden" class="js-css-hidden">nope</div>
            |<div id="v-hidden-attr" hidden><span id="v-hidden-attr-child">nope</span></div>
            |<input id="v-input-hidden" type="hidden" value="secret">
            |<div id="v-vis-hidden" style="visibility: hidden"><span id="v-vis-child">nope</span><span id="v-vis-override" style="visibility: visible">shown</span></div>
            |<div id="v-opacity-zero" style="opacity: 0">transparent</div>""".stripMargin
        dom.document.body.appendChild(container)
        try f(DomZipperJs(container))
        finally {
          dom.document.body.removeChild(container)
          ()
        }
      }

      "normal" - withMounted { z =>
        assertEq(z("#v-normal").visible, true)
        assertEq(z("#v-normal").hidden, false)
      }
      "displayNone" - withMounted { z =>
        assertEq(z("#v-none").visible, false)
        assertEq(z("#v-none").hidden, true)
        assertEq(z("#v-none-child").visible, false)
        assertEq(z("#v-none-child").hidden, true)
      }
      "cssClass" - withMounted { z =>
        assertEq(z("#v-css-hidden").visible, false)
        assertEq(z("#v-css-hidden").hidden, true)
      }
      "hiddenAttr" - withMounted { z =>
        assertEq(z("#v-hidden-attr").visible, false)
        assertEq(z("#v-hidden-attr").hidden, true)
        assertEq(z("#v-hidden-attr-child").visible, false)
      }
      "inputHidden" - withMounted { z =>
        assertEq(z("#v-input-hidden").visible, false)
        assertEq(z("#v-input-hidden").hidden, true)
      }
      "visibility" - withMounted { z =>
        assertEq(z("#v-vis-hidden").visible, false)
        assertEq(z("#v-vis-child").visible, false)
        assertEq(z("#v-vis-override").visible, true)
        assertEq(z("#v-vis-override").hidden, false)
      }
      "opacityZero" - withMounted { z =>
        assertEq(z("#v-opacity-zero").visible, true)
        assertEq(z("#v-opacity-zero").hidden, false)
      }
      "live" - withMounted { z =>
        val el = z("#v-normal")
        assertEq(el.visible, true)
        el.domAsHtml.style.display = "none"
        assertEq(el.visible, false)
        assertEq(el.hidden, true)
      }
      "detached" - withMounted { z =>
        val el = z("#v-normal")
        assertEq(el.visible, true)
        el.dom.parentNode.removeChild(el.dom)
        assertEq(el.visible, false)
        assertEq(el.hidden, true)
      }
    }

    "textContent" - {
      val div = dom.document.createElement("div")
      div.innerHTML =
        """<section>
          |  <div id="tc-hidden" style="display: none"><span>nope</span></div>
          |  <div id="tc-ws">  hello   world  <!-- comment --></div>
          |  <div id="tc-style"><style>.a{}</style>hi<!-- c --></div>
          |</section>""".stripMargin
      val z = DomZipperJs(div)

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
      val div = dom.document.createElement("div")
      div.innerHTML =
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
          |</section>""".stripMargin
      val z = DomZipperJs(div)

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

    "valueLiveAndControls" - {
      val div = dom.document.createElement("div")
      div.innerHTML =
        """<form>
          |  <input id="i1" type="text" value="init">
          |  <input id="i2" type="text">
          |  <textarea id="ta">hello</textarea>
          |  <select id="sel"><option value="v1">One</option><option value="v2" selected>Two</option></select>
          |  <button id="btn" value="ok">OK</button>
          |</form>""".stripMargin
      val z = DomZipperJs(div)
      assertEq(z("#i2").value, "")
      assertEq(z("#ta").value, "hello")
      assertEq(z("#sel").value, "v2")
      assertEq(z("#btn").value, "ok")

      z("#i1").domAsInput.value = "updated"
      assertEq(z("#i1").value, "updated")
      z("#ta").domAsTextArea.value = "changed"
      assertEq(z("#ta").value, "changed")
    }

    "checkedLiveAndRadio" - {
      val div = dom.document.createElement("div")
      div.innerHTML =
        """<form>
          |  <input id="cb" type="checkbox" checked>
          |  <input id="r1" type="radio" name="g" value="1">
          |  <input id="r2" type="radio" name="g" value="2">
          |</form>""".stripMargin
      val z = DomZipperJs(div)
      assertEq(z("#cb").checked, true)
      z("#cb").domAsInput.checked = false
      assertEq(z("#cb").checked, false)

      z("#r1").domAsInput.checked = true
      assertEq(z("#r1").checked, true)
      assertEq(z("#r2").checked, false)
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

      var checks = 0
      val found = $.exists("option", el => { checks += 1; el.innerText == "Volvo" })
      assert(found)
      assertEq(checks, 1)
    }

    "editables" - {
      val div = dom.document.createElement("div")
      div.innerHTML =
        """<form>
          |  <input id="i1" type="text">
          |  <input id="i2" type="text" disabled>
          |  <textarea id="t1"></textarea>
          |  <textarea id="t2" disabled></textarea>
          |  <select id="s1"><option>a</option></select>
          |  <select id="s2" disabled><option>b</option></select>
          |</form>""".stripMargin
      val z = DomZipperJs(div)
      assertEq(z.editables0n.map(_.getAttribute("id")), Vector(Some("i1"), Some("t1"), Some("s1")))
      assertEq(z.editables1n.map(_.getAttribute("id")), Vector(Some("i1"), Some("t1"), Some("s1")))
      val single = dom.document.createElement("div")
      single.innerHTML = """<input id="only"><input id="off" disabled>"""
      assertEq(DomZipperJs(single).editables01.map(_.getAttribute("id")), Some(Some("only")))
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
      val div = dom.document.createElement("div")
      div.setAttribute("class", "alpha\n  beta\tgamma")
      assertEq(DomZipperJs(div).classes, Set("alpha", "beta", "gamma"))
    }

    "scrubHtmlAndComonadAndConsistency" - {
      val div = dom.document.createElement("div")
      div.innerHTML = "<span>hello</span>"
      val z = DomZipperJs(div)

      assertEq(z.scrubHtml(_.replace("hello", "world"))("span").outerHTML, "<span>world</span>")

      val sp = z("span")
      assertEq(sp.map(_.textContent).extract, "hello")
      assertEq(sp.map(_.textContent).unmap.extract.textContent, "hello")
      assertEq(sp.extend(_.tagName.toLowerCase).extract, "span")
      assertEq(sp.duplicate.extract.innerText, "hello")
      assertEq(sp.prepare(_.innerText)(), "hello")

      val zOpt = DomZipperJs.failToOption(div)
      assertEq(zOpt.ensureConsistency(_.innerText), Some("hello"))
      val inconsistent = zOpt.ensureConsistency { d =>
        div.firstElementChild.textContent = "mutated"
        d.innerText
      }
      assertEq(inconsistent, None)
    }

    "domAsAndDomsAs" - {
      val div = dom.document.createElement("div")
      div.innerHTML = """<input id="i" value="v"><button id="b">B</button><textarea id="t">T</textarea>"""
      val z = DomZipperJs(div)
      assertEq(z("#i").domAsInput.value, "v")
      assertEq(z("#b").domAsButton.textContent, "B")
      assertEq(z("#t").domAsTextArea.value, "T")
      assertEq(z("#i").domAsHtml.id, "i")
      assertEq(z.collect1n("input").domsAsInput.map(_.id), Vector("i"))
      assertEq(z.collect1n("button").domsAsButton.map(_.id), Vector("b"))
      assertEq(z.collect1n("textarea").domsAsTextArea.map(_.id), Vector("t"))
      assertEq(z.collect1n("input").domsAsHtml.map(_.id), Vector("i"))
      assert(z("#b").failToOption.domAsInput.isEmpty)
      assert(z("#i").failToOption.domAsButton.isEmpty)
      assert(z("#i").failToOption.domAsTextArea.isEmpty)
    }

    "rootBodyAndThrowErrors" - {
      assert($.exists("form"))
      assertEq(DomZipperJs.root.tagName.toLowerCase, "html")
      assertEq(DomZipperJs.body.tagName.toLowerCase, "body")
      val z = $.failToOption.throwErrors
      intercept[DomZipperException] {
        z("nonexistent")
        ()
      }
      ()
    }

  }
}

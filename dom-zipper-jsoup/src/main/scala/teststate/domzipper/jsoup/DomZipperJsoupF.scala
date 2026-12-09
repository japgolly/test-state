package teststate.domzipper.jsoup

import java.util.regex.Pattern
import org.jsoup.Jsoup
import org.jsoup.nodes.{Document, Element}
import scala.annotation.tailrec
import scala.jdk.CollectionConverters._
import teststate.domzipper.DomZipper.{CssSelResult, Layer}
import teststate.domzipper.ErrorHandler.ErrorHandlerOptionOps
import teststate.domzipper._

object DomZipperJsoupF {

  type Dom = JsoupElement

  type DomCollection[F[_], C[_], A] = DomZipper.DomCollection[DomZipperJsoupF, F, C, Dom, A]

  type CssSelEngine = DomZipper.CssSelEngine[Dom, Dom]

  private implicit val cssSelJsoup: CssSelEngine =
    DomZipper.CssSelEngine((css, parent) => parent.select(css))

  private val rootDomFn: DomZipperBase.Layers[Dom] => Dom =
    _.latest.dom

  private val startsWithBodyTag =
    Pattern.compile("^\\s*<body(?:\\s|>|/)", Pattern.CASE_INSENSITIVE)

  @tailrec
  private def isAriaDisabled(cur: Element): Boolean =
    cur match {
      case null | _: Document => false
      case _ =>
        if (cur.hasAttr("aria-disabled"))
          cur.attr("aria-disabled").trim.toLowerCase match {
            case "true"  => true
            case "false" => false
            case _       => isAriaDisabled(cur.parent())
          }
        else
          isAriaDisabled(cur.parent())
    }

  @tailrec
  private def isInDisabledFieldset(child: Element, parent: Element): Boolean =
    parent match {
      case null | _: Document => false
      case _ =>
        if (parent.tagName.equalsIgnoreCase("fieldset") && parent.hasAttr("disabled")) {
          val firstLegend = parent.children().asScala.find(_.tagName.equalsIgnoreCase("legend"))
          if (firstLegend.contains(child))
            isInDisabledFieldset(parent, parent.parent())
          else
            true
        } else
          isInDisabledFieldset(parent, parent.parent())
    }

  @tailrec
  private def isContentEditable(cur: Element): Boolean =
    cur match {
      case null | _: Document => false
      case _ =>
        if (cur.hasAttr("contenteditable"))
          cur.attr("contenteditable").trim.toLowerCase match {
            case "" | "true" | "plaintext-only" => true
            case "false"                        => false
            case _                              => isContentEditable(cur.parent())
          }
        else
          isContentEditable(cur.parent())
    }

  private val importantSuffix =
    Pattern.compile("\\s*!important\\s*$", Pattern.CASE_INSENSITIVE)

  private def inlineStyleProp(el: Element, prop: String): Option[String] =
    if (!el.hasAttr("style")) None
    else {
      var found: Option[String] = None
      val decls = el.attr("style").split(';')
      var i = 0
      while (i < decls.length) {
        val d = decls(i)
        val colon = d.indexOf(':')
        if (colon > 0) {
          val k = d.substring(0, colon).trim
          if (k.equalsIgnoreCase(prop)) {
            val raw = d.substring(colon + 1).trim
            val v = importantSuffix.matcher(raw).replaceFirst("").trim.toLowerCase
            if (v.nonEmpty) found = Some(v)
          }
        }
        i += 1
      }
      found
    }

  private def isElementVisible(el: Element): Boolean =
    if (el.tagName.equalsIgnoreCase("input") && el.attr("type").trim.equalsIgnoreCase("hidden"))
      false
    else {
      @tailrec
      def loop(cur: Element, visibilityResolved: Boolean): Boolean =
        cur match {
          case null | _: Document => true
          case _ =>
            if (cur.hasAttr("hidden") || inlineStyleProp(cur, "display").contains("none"))
              false
            else if (!visibilityResolved)
              inlineStyleProp(cur, "visibility") match {
                case Some("hidden" | "collapse") => false
                case Some("visible")             => loop(cur.parent(), visibilityResolved = true)
                case _                           => loop(cur.parent(), visibilityResolved = false)
              }
            else
              loop(cur.parent(), visibilityResolved = true)
        }
      loop(el, visibilityResolved = false)
    }

  final class Constructors[F[_]](implicit F: ErrorHandler[F]) {

    def apply(name: String, e: Element)(implicit scrub: HtmlScrub): DomZipperJsoupF[F, Dom] =
      new DomZipperJsoupF(DomZipperBase.Layers init Layer(name, "", JsoupElement(e)), rootDomFn)

    def apply(doc: Document)(implicit scrub: HtmlScrub): DomZipperJsoupF[F, Dom] =
      apply("root", doc)

    def html(doc: Document)(implicit scrub: HtmlScrub): DomZipperJsoupF[F, Dom] =
      apply("html", doc.selectFirst("html"))

    def body(doc: Document)(implicit scrub: HtmlScrub): DomZipperJsoupF[F, Dom] =
      apply("body", doc.body())

    def parseHtml(html: String)(implicit scrub: HtmlScrub): DomZipperJsoupF[F, Dom] =
      this.html(Jsoup.parse(html))

    def parseBody(bodyHtml: String)(implicit scrub: HtmlScrub): DomZipperJsoupF[F, Dom] = {
      val wrapped =
        if (startsWithBodyTag.matcher(bodyHtml).find())
          s"<html>$bodyHtml</html>"
        else
          s"<html><body>$bodyHtml</body></html>"
      val j = Jsoup.parse(wrapped).selectFirst("body")
      apply("body", j)
    }

    def failBy[G[_]: ErrorHandler]: Constructors[G]   = new Constructors
    def failToOption: Constructors[Option           ] = failBy(ErrorHandler.ReturnOption)
    def failToEither: Constructors[Either[String, *]] = failBy(ErrorHandler.ReturnEither)

    type DomCollection [      C[_], A] = DomZipperJsoupF.DomCollection[F, C, A]
    type DomCollectionF[G[_], C[_], A] = DomZipperJsoupF.DomCollection[G, C, A]
  }
}

import DomZipperJsoupF.{CssSelEngine, Dom}

final class DomZipperJsoupF[F[_], A](override protected val layers: DomZipperBase.Layers[Dom],
                                     override protected val peek: DomZipperBase.Layers[Dom] => A
                                   )(implicit
                                     override protected val $: CssSelEngine,
                                     override protected[domzipper] val htmlScrub: HtmlScrub,
                                     override protected val F: ErrorHandler[F]
                                   ) extends DomZipperBase.WithStore[F, Dom, A, DomZipperJsoupF] {

  override protected def newStore[B](pos: Pos, peek: Peek[B]): DomZipperJsoupF[F, B] =
    new DomZipperJsoupF(pos, peek)

  override def isCapable(c: DomZipper.Capability) = c match {
    case DomZipper.Capability.Checked
       | DomZipper.Capability.Disabled
       | DomZipper.Capability.Editable
       | DomZipper.Capability.ReadOnly
       | DomZipper.Capability.Selected
       | DomZipper.Capability.Value
       | DomZipper.Capability.Visible
       => false
  }

  override def unmap =
    new DomZipperJsoupF(layers, DomZipperJsoupF.rootDomFn)

  override protected def self = this

  override protected def copySelf[G[_]](h: HtmlScrub, g: ErrorHandler[G]) =
    new DomZipperJsoupF(layers, peek)($, h, g)

  override protected def rawChildren: CssSelResult[Dom] =
    dom.children

  override protected def rawChildren(sel: String): CssSelResult[Dom] =
    dom.selectChildren(sel)

  override protected def _parent: F[Dom] =
    F.option(dom.parent, enrichErr("Dom doesn't have a parent."))

  override def matches(sel: String): F[Boolean] =
    F.attempt(dom.matches(sel))

  override def getAttribute(name: String): Option[String] =
    dom.attr(name)

  override protected[domzipper] def _outerHTML =
    dom.outerHtml

  override protected[domzipper] def _innerHTML =
    dom.innerHtml

  override def innerText: String =
    dom.innerText

  override def textContent: String =
    dom.textContent

  override def value: F[String] =
    dom.getTagName.toUpperCase match {
      case "TEXTAREA" =>
        F.pass(dom.underlying.text())
      case "INPUT" | "BUTTON" =>
        F.pass(dom.attr("value").getOrElse(""))
      case "OPTION" =>
        F.pass(dom.attr("value").getOrElse(dom.innerText))
      case "SELECT" =>
        F.map(selectedOption)(col =>
          col.headOption.fold("")(o => o.getAttribute("value").getOrElse(o.innerText)))
      case _ =>
        dom.attr("value") orFail enrichErr(s".value failed on <${dom.getTagName}>.")
    }

  override def checked: F[Boolean] =
    F pass dom.isSelected

  override def disabled: F[Boolean] = {
    val el = dom.underlying
    dom.getTagName.toUpperCase match {
      case "BUTTON" | "INPUT" | "SELECT" | "TEXTAREA" | "FIELDSET" =>
        F pass (el.hasAttr("disabled") || DomZipperJsoupF.isInDisabledFieldset(el, el.parent()) || DomZipperJsoupF.isAriaDisabled(el))
      case "OPTION" =>
        val optgroupDisabled = Option(el.parent()).exists(p => p.tagName.equalsIgnoreCase("optgroup") && p.hasAttr("disabled"))
        F pass (el.hasAttr("disabled") || optgroupDisabled || DomZipperJsoupF.isAriaDisabled(el))
      case "OPTGROUP" =>
        F pass (el.hasAttr("disabled") || DomZipperJsoupF.isAriaDisabled(el))
      case "A" | "AREA" if el.hasAttr("href") =>
        F pass DomZipperJsoupF.isAriaDisabled(el)
      case _ =>
        val role = el.attr("role").trim.toLowerCase
        F pass (DomZipper.AriaDisabledRoles.contains(role) && DomZipperJsoupF.isAriaDisabled(el))
    }
  }

  override def classes: Set[String] =
    dom.classNames

  override def tagName =
    dom.getTagName

  override def readOnly: F[Boolean] =
    dom.getTagName.toUpperCase match {
      case "INPUT" | "TEXTAREA" => F pass dom.attr("readonly").nonEmpty
      case tag                  => F fail enrichErr(s".readOnly failed on <$tag>.")
    }

  override def editable: F[Boolean] = {
    val el = dom.underlying
    val isAriaReadOnly = el.attr("aria-readonly").trim.equalsIgnoreCase("true")
    dom.getTagName.toUpperCase match {
      case "INPUT" | "TEXTAREA" =>
        val isDisabled = el.hasAttr("disabled") || DomZipperJsoupF.isInDisabledFieldset(el, el.parent()) || DomZipperJsoupF.isAriaDisabled(el)
        val isReadOnly = el.hasAttr("readonly") || isAriaReadOnly
        F pass (!isDisabled && !isReadOnly)
      case "SELECT" =>
        val isDisabled = el.hasAttr("disabled") || DomZipperJsoupF.isInDisabledFieldset(el, el.parent()) || DomZipperJsoupF.isAriaDisabled(el)
        F pass (!isDisabled && !isAriaReadOnly)
      case _ =>
        val role = el.attr("role").trim.toLowerCase
        if (DomZipper.AriaEditableRoles.contains(role))
          F pass (!DomZipperJsoupF.isAriaDisabled(el) && !isAriaReadOnly)
        else if (DomZipperJsoupF.isContentEditable(el))
          F pass true
        else
          F fail enrichErr(s".editable failed on <${dom.getTagName}>.")
    }
  }

  override def visible: F[Boolean] =
    F pass DomZipperJsoupF.isElementVisible(dom.underlying)

  override protected def _ancestor(sel: String): Option[Dom] =
    Option(dom.underlying.closest(sel)).map(JsoupElement.apply)
}

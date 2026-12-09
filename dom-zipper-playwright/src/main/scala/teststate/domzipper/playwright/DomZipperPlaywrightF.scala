package teststate.domzipper.playwright

import com.microsoft.playwright._
import scala.jdk.CollectionConverters._
import scala.util.control.NonFatal
import teststate.domzipper.DomZipper.{CssSelResult, Layer}
import teststate.domzipper.ErrorHandler.ErrorHandlerOptionOps
import teststate.domzipper._

object DomZipperPlaywrightF {
  type Dom = Locator

  type DomCollection[F[_], C[_], A] = DomZipper.DomCollection[DomZipperPlaywrightF, F, C, Dom, A]

  type CssSelEngine = DomZipper.CssSelEngine[Dom, Dom]

  private implicit val cssSelPlaywright: CssSelEngine =
    DomZipper.CssSelEngine { (css, parent) =>
      val loc = parent.locator("css=" + css)
      loc.all().asScala.toVector
    }

  private val rootDomFn: DomZipperBase.Layers[Dom] => Dom =
    _.latest.dom

  private val whitespaceRegex =
    "\\s+".r.pattern

  final class Constructors[F[_]](implicit F: ErrorHandler[F]) {

    def apply(name: String, loc: Locator)(implicit scrub: HtmlScrub): DomZipperPlaywrightF[F, Dom] = {
      assert(loc.count() == 1,
        s"Locator [$loc] must point to exactly one element, but points to ${loc.count()} elements.")
      new DomZipperPlaywrightF(DomZipperBase.Layers init Layer(name, "", loc), rootDomFn)
    }

    def html(page: Page)(implicit scrub: HtmlScrub): DomZipperPlaywrightF[F, Dom] =
      apply("html", page.locator("css=html"))

    def body(page: Page)(implicit scrub: HtmlScrub): DomZipperPlaywrightF[F, Dom] =
      apply("body", page.locator("css=body"))

    def failBy[G[_]: ErrorHandler]: Constructors[G]   = new Constructors
    def failToOption: Constructors[Option           ] = failBy(ErrorHandler.ReturnOption)
    def failToEither: Constructors[Either[String, *]] = failBy(ErrorHandler.ReturnEither)

    type DomCollection [      C[_], A] = DomZipperPlaywrightF.DomCollection[F, C, A]
    type DomCollectionF[G[_], C[_], A] = DomZipperPlaywrightF.DomCollection[G, C, A]
  }
}

import DomZipperPlaywrightF.{CssSelEngine, Dom}

final class DomZipperPlaywrightF[F[_], A](override protected val layers: DomZipperBase.Layers[Dom],
                                          override protected val peek: DomZipperBase.Layers[Dom] => A
                                        )(implicit
                                          override protected val $: CssSelEngine,
                                          override protected[domzipper] val htmlScrub: HtmlScrub,
                                          override protected val F: ErrorHandler[F]
                                        ) extends DomZipperBase.WithStore[F, Dom, A, DomZipperPlaywrightF] {

  override protected def newStore[B](pos: Pos, peek: Peek[B]): DomZipperPlaywrightF[F, B] =
    new DomZipperPlaywrightF(pos, peek)

  override def isCapable(c: DomZipper.Capability) = c match {
    case DomZipper.Capability.Checked
       | DomZipper.Capability.Disabled
       | DomZipper.Capability.Editable
       | DomZipper.Capability.ReadOnly
       | DomZipper.Capability.Selected
       | DomZipper.Capability.Value
       | DomZipper.Capability.Visible
       => true
  }

  override def unmap =
    new DomZipperPlaywrightF(layers, DomZipperPlaywrightF.rootDomFn)

  override protected def self = this

  override protected def copySelf[G[_]](h: HtmlScrub, g: ErrorHandler[G]) =
    new DomZipperPlaywrightF(layers, peek)($, h, g)

  override protected def rawChildren: CssSelResult[Dom] =
    dom.locator("css=:scope > *").all().asScala.toVector

  override protected def rawChildren(sel: String): CssSelResult[Dom] =
    dom.locator("css=:scope > :is(" + sel + ")").all().asScala.toVector

  override protected def _parent: F[Dom] = {
    val p = dom.locator("xpath=..")
    F.option(Option.unless(p.count() == 0)(p), enrichErr("Element doesn't have a parent."))
  }

  override def matches(sel: String): F[Boolean] =
    F.attempt(dom.evaluate("(el, sel) => el.matches(sel)", sel).asInstanceOf[Boolean])

  override def getAttribute(name: String): Option[String] =
    Option(dom.getAttribute(name))

  override protected[domzipper] def _outerHTML =
    dom.evaluate("el => el.outerHTML").asInstanceOf[String]

  override protected[domzipper] def _innerHTML =
    dom.innerHTML()

  override def innerText: String =
    dom.innerText()

  override def textContent: String =
    Option(dom.textContent()).getOrElse("")

  override def value: F[String] =
    Option(dom.evaluate("el => el.value == null ? null : String(el.value)"))
      .map(_.toString) orFail enrichErr(s".value failed on <$tagName>.")

  override def checked: F[Boolean] =
    F.attempt(dom.isChecked())

  override def disabled: F[Boolean] =
    F.attempt(dom.isDisabled())

  override def classes: Set[String] =
    dom.getAttribute("class") match {
      case null => Set.empty
      case s    => DomZipperPlaywrightF.whitespaceRegex.split(s).filter(_.nonEmpty).toSet
    }

  override def tagName =
    dom.evaluate("el => el.tagName").asInstanceOf[String]

  override def readOnly: F[Boolean] =
    Option(dom.evaluate("el => el.readOnly == null ? null : el.readOnly"))
      .map(_.asInstanceOf[Boolean])
      .orFail(enrichErr(s".readOnly failed on <$tagName>."))

  override def editable: F[Boolean] =
    try
      F pass dom.isEditable()
    catch {
      case NonFatal(e) =>
        F fail enrichErr(Option(e.getMessage).getOrElse(e.toString))
    }

  override def visible: F[Boolean] =
    F.attempt(dom.isVisible())

  override protected def _ancestor(sel: String): Option[Dom] = {
    val matches = dom.locator("xpath=ancestor-or-self::*").and(dom.page().locator("css=" + sel))
    Option.unless(matches.count() == 0)(matches.last())
  }
}

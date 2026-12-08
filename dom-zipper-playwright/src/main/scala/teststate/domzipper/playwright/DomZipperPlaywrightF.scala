package teststate.domzipper.playwright

import com.microsoft.playwright._
import scala.jdk.CollectionConverters._
import teststate.domzipper.DomZipper.{CssSelResult, Layer}
import teststate.domzipper.ErrorHandler.ErrorHandlerOptionOps
import teststate.domzipper._

object DomZipperPlaywrightF {
  type Dom = PlaywrightElement

  type DomCollection[F[_], C[_], A] = DomZipper.DomCollection[DomZipperPlaywrightF, F, C, Dom, A]

  type CssSelEngine = DomZipper.CssSelEngine[Dom, Dom]

  private implicit val cssSelPlaywright: CssSelEngine =
    DomZipper.CssSelEngine { (css, parent) =>
      val loc = parent.locator.locator("css=" + css)
      loc.all().asScala.iterator.map(PlaywrightElement.apply).toVector
    }

  private val rootDomFn: DomZipperBase.Layers[Dom] => Dom =
    _.latest.dom

  final class Constructors[F[_]](implicit F: ErrorHandler[F]) {

    def apply(name: String, loc: Locator)(implicit scrub: HtmlScrub): DomZipperPlaywrightF[F, Dom] =
      new DomZipperPlaywrightF(DomZipperBase.Layers init Layer(name, "", PlaywrightElement(loc)), rootDomFn)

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
       | DomZipper.Capability.Selected
       | DomZipper.Capability.Value
       => true
  }

  override def unmap =
    new DomZipperPlaywrightF(layers, DomZipperPlaywrightF.rootDomFn)

  override protected def self = this

  override protected def copySelf[G[_]](h: HtmlScrub, g: ErrorHandler[G]) =
    new DomZipperPlaywrightF(layers, peek)($, h, g)

  override protected def rawChildren: CssSelResult[Dom] =
    dom.children()

  override protected def rawChildren(sel: String): CssSelResult[Dom] =
    dom.children(sel)

  override protected def _parent: F[Dom] =
    F.option(dom.parent(), enrichErr("Element doesn't have a parent."))

  override def matches(sel: String): F[Boolean] =
    F.attempt(dom.matches(sel))

  override def getAttribute(name: String): Option[String] =
    Option(dom.locator.getAttribute(name))

  override protected[domzipper] def _outerHTML =
    dom.outerHTML()

  override protected[domzipper] def _innerHTML =
    dom.locator.innerHTML()

  override def innerText: String =
    dom.locator.innerText()

  override def value: F[String] =
    Option(dom.locator.getAttribute("value")) orFail enrichErr(s".value failed on <${dom.tagName()}>.")

  override def checked: F[Boolean] =
    F pass dom.locator.isChecked()

  override def disabled: F[Boolean] =
    F pass dom.locator.isDisabled()

  override def classes: Set[String] =
    dom.classNames().toSet

  override def tagName =
    dom.tagName()
}

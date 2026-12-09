package teststate.domzipper.selenium

import org.openqa.selenium.{By, WebDriver, WebElement}
import scala.jdk.CollectionConverters._
import teststate.domzipper.DomZipper.{CssSelResult, Layer}
import teststate.domzipper.ErrorHandler.ErrorHandlerOptionOps
import teststate.domzipper._
import teststate.selenium.util.SeleniumExt._

object DomZipperSeleniumF {

  // The Function0 part here means that DomZipperSelenium has the same types as FastDomZipperSelenium.
  // This means one can switch their types from one to the other without having to change usage.
  type Dom = () => WebElement

  type DomCollection[F[_], C[_], A] = DomZipper.DomCollection[DomZipperSeleniumF, F, C, Dom, A]

  type CssSelEngine = DomZipper.CssSelEngine[Dom, Dom]

  private implicit val cssSelSelenium: CssSelEngine =
    DomZipper.CssSelEngine((css, parent) => parent().findElements(By.cssSelector(css)).asScala.iterator.map(() => _).toVector)

  private val rootDomFn: DomZipperBase.Layers[Dom] => Dom =
    _.latest.dom

  private val isAriaDisabledJs: String =
    """function isAriaDisabled(e) {
      |  for (var cur = e; cur; cur = cur.parentElement) {
      |    var v = cur.getAttribute('aria-disabled');
      |    if (v != null) {
      |      var lv = v.trim().toLowerCase();
      |      if (lv === 'true') return true;
      |      if (lv === 'false') return false;
      |    }
      |  }
      |  return false;
      |}""".stripMargin

  private val disabledJs: String = {
    val roles = DomZipper.AriaDisabledRoles.mkString("|")
    s"""return (function(el) {
       |  $isAriaDisabledJs
       |  var tag = el.tagName.toUpperCase();
       |  if (tag === 'BUTTON' || tag === 'INPUT' || tag === 'SELECT' || tag === 'TEXTAREA' || tag === 'OPTION' || tag === 'OPTGROUP' || tag === 'FIELDSET') {
       |    return Boolean(el.disabled || el.matches(':disabled') || isAriaDisabled(el));
       |  }
       |  if ((tag === 'A' || tag === 'AREA') && el.hasAttribute('href')) {
       |    return isAriaDisabled(el);
       |  }
       |  var role = (el.getAttribute('role') || '').trim().toLowerCase();
       |  return Boolean(role && /^($roles)$$/.test(role) && isAriaDisabled(el));
       |})(arguments[0]);""".stripMargin
  }

  private val editableJs: String = {
    val roles = DomZipper.AriaEditableRoles.mkString("|")
    s"""return (function(el) {
       |  $isAriaDisabledJs
       |  function isAriaReadOnly(e) {
       |    var v = e.getAttribute('aria-readonly');
       |    return v != null && v.trim().toLowerCase() === 'true';
       |  }
       |  var tag = el.tagName.toUpperCase();
       |  if (tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT') {
       |    if (el.disabled || el.matches(':disabled') || isAriaDisabled(el)) return false;
       |    if (el.readOnly || isAriaReadOnly(el)) return false;
       |    return true;
       |  }
       |  var role = (el.getAttribute('role') || '').trim().toLowerCase();
       |  if (role && /^($roles)$$/.test(role)) {
       |    return !isAriaDisabled(el) && !isAriaReadOnly(el);
       |  }
       |  if (el.isContentEditable) {
       |    return true;
       |  }
       |  return null;
       |})(arguments[0]);""".stripMargin
  }

  private val visibleJs: String =
    """return (function isVis(el) {
      |  if (!el || !el.isConnected) return false;
      |  var style = window.getComputedStyle(el);
      |  if (!style || style.visibility === 'hidden' || style.visibility === 'collapse') return false;
      |  if (style.display === 'contents') {
      |    for (var c = el.firstChild; c; c = c.nextSibling) {
      |      if (c.nodeType === 1 && isVis(c)) return true;
      |      if (c.nodeType === 3) {
      |        var range = document.createRange();
      |        range.selectNodeContents(c);
      |        var cr = range.getBoundingClientRect();
      |        if (cr.width > 0 && cr.height > 0) return true;
      |      }
      |    }
      |    return false;
      |  }
      |  var rect = el.getBoundingClientRect();
      |  return rect.width > 0 && rect.height > 0;
      |})(arguments[0]);""".stripMargin

  final class Constructors[F[_]](implicit F: ErrorHandler[F]) {

    def apply(name: String, webElement: WebElement)(implicit scrub: HtmlScrub, driver: WebDriver): DomZipperSeleniumF[F, Dom] =
      new DomZipperSeleniumF(DomZipperBase.Layers init Layer(name, "", () => webElement), rootDomFn)

    def apply(webElement: WebElement)(implicit scrub: HtmlScrub, driver: WebDriver): DomZipperSeleniumF[F, Dom] =
      apply("<provided>", webElement)

    def apply(name: String, webElement: WebElement, driver: WebDriver)(implicit scrub: HtmlScrub): DomZipperSeleniumF[F, Dom] =
      apply(name, webElement)(scrub, driver)

    def apply(webElement: WebElement, driver: WebDriver)(implicit scrub: HtmlScrub): DomZipperSeleniumF[F, Dom] =
      apply(webElement)(scrub, driver)

    def tag(tag: String, driver: WebDriver)(implicit scrub: HtmlScrub): DomZipperSeleniumF[F, Dom] =
      apply(tag, driver.findElement(By.tagName(tag)))(scrub, driver)

    def html(driver: WebDriver)(implicit scrub: HtmlScrub): DomZipperSeleniumF[F, Dom] =
      tag("html", driver)

    def body(driver: WebDriver)(implicit scrub: HtmlScrub): DomZipperSeleniumF[F, Dom] =
      tag("body", driver)

    def failBy[G[_]: ErrorHandler]: Constructors[G]   = new Constructors
    def failToOption: Constructors[Option           ] = failBy(ErrorHandler.ReturnOption)
    def failToEither: Constructors[Either[String, *]] = failBy(ErrorHandler.ReturnEither)

    type DomCollection [      C[_], A] = DomZipperSeleniumF.DomCollection[F, C, A]
    type DomCollectionF[G[_], C[_], A] = DomZipperSeleniumF.DomCollection[G, C, A]
  }
}

import DomZipperSeleniumF.Dom

final class DomZipperSeleniumF[F[_], A](override protected val layers: DomZipperBase.Layers[Dom],
                                        override protected val peek: DomZipperBase.Layers[Dom] => A
                                      )(implicit
                                        override protected val $: DomZipperSeleniumF.CssSelEngine,
                                        override protected[domzipper] val htmlScrub: HtmlScrub,
                                        override protected val F: ErrorHandler[F],
                                        driver: WebDriver
                                      ) extends DomZipperBase.WithStore[F, Dom, A, DomZipperSeleniumF] {

  override protected def newStore[B](pos: Pos, peek: Peek[B]): DomZipperSeleniumF[F, B] =
    new DomZipperSeleniumF(pos, peek)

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
    new DomZipperSeleniumF(layers, DomZipperSeleniumF.rootDomFn)

  override protected def self = this

  override protected def copySelf[G[_]](h: HtmlScrub, g: ErrorHandler[G]) =
    new DomZipperSeleniumF(layers, peek)($, h, g, driver)

  override protected def _parent: F[Dom] =
    F.flatMap(F.attempt(dom().parent()(driver))) { p =>
      if (p == null)
        F.fail(enrichErr("Element doesn't have a parent."))
      else
        F.pass(() => p)
    }

  override protected[domzipper] def _outerHTML: String =
    Option(dom().getDomProperty("outerHTML")).getOrElse("null")

  override protected[domzipper] def _innerHTML: String =
    Option(dom().getDomProperty("innerHTML")).getOrElse("null")

  override protected def rawChildren: CssSelResult[Dom] =
    dom().children().map(() => _)

  override protected def rawChildren(sel: String): CssSelResult[Dom] = {
    val results = runCssQuery(sel)
    if (results.isEmpty)
      Vector.empty
    else {
      // WebElement implements hashCode and equals sensibly
      val all: Set[WebElement] = results.iterator.map(_()).toSet
      dom().children().iterator.filter(all.contains).map(() => _).toVector
    }
  }

  override def matches(css: String): F[Boolean] =
    F.attempt(
      java.lang.Boolean.TRUE.equals(
        driver.executeJsOrThrow("return arguments[0].matches(arguments[1])", dom(), css)))

  override def getAttribute(name: String): Option[String] =
    try
      Option(dom().getAttribute(name))
    catch {
      // javascript error: a.getAttributeNode is not a function
      case _: org.openqa.selenium.JavascriptException =>
        None
    }

  override def tagName: String =
    dom().getTagName()

  override def innerText: String =
    dom().getText()

  override def textContent: String =
    Option(dom().getDomProperty("textContent")).getOrElse("")

  override def checked: F[Boolean] =
    F pass dom().isSelected()

  override def disabled: F[Boolean] =
    F pass java.lang.Boolean.TRUE.equals(driver.executeJsOrThrow(DomZipperSeleniumF.disabledJs, dom()))

  override def classes: Set[String] =
    dom().classes()

  override def value: F[String] =
    Option(dom().getDomProperty("value")) orFail enrichErr(s".value failed on <${dom().getTagName}>.")

  override def readOnly: F[Boolean] =
    Option(dom().getDomProperty("readOnly"))
      .map(java.lang.Boolean.parseBoolean)
      .orFail(enrichErr(s".readOnly failed on <${dom().getTagName}>."))

  override def editable: F[Boolean] =
    driver.executeJsOrThrow(DomZipperSeleniumF.editableJs, dom()) match {
      case b: java.lang.Boolean => F pass b.booleanValue
      case _                    => F fail enrichErr(s".editable failed on <${dom().getTagName}>.")
    }

  override def visible: F[Boolean] =
    F pass java.lang.Boolean.TRUE.equals(driver.executeJsOrThrow(DomZipperSeleniumF.visibleJs, dom()))

  override def ariaRole: Option[String] =
    DomZipper.normalizeAriaRole(dom().getAriaRole())

  override protected def _ancestor(sel: String): Option[Dom] =
    Option(driver.executeJsOrThrow("return arguments[0].closest(arguments[1])", dom(), sel).asInstanceOf[WebElement])
      .map(e => () => e)
}

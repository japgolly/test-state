package teststate.domzipper

import org.scalajs.dom
import org.scalajs.dom.html
import scala.annotation.tailrec
import scala.reflect.ClassTag
import scala.scalajs.js
import teststate.domzipper.DomZipper.{CssSelResult, Layer}
import teststate.domzipper.ErrorHandler.ErrorHandlerOptionOps

object DomZipperJsF {
  type Dom = dom.Element

  type DomCollection[F[_], C[_], A] = DomZipper.DomCollection[DomZipperJsF, F, C, Dom, A]

  type CssSelEngine = DomZipper.CssSelEngine[Dom, Dom]

  def safeCastDom[F[_], D <: Dom](dom: Dom)(implicit ct: ClassTag[D], F: ErrorHandler[F]): F[D] =
    safeCastDom(dom, identity)

  def safeCastDom[F[_], D <: Dom](dom: Dom, enrichErr: String => String)(implicit ct: ClassTag[D], F: ErrorHandler[F]): F[D] =
    ct.unapply(dom) orFail enrichErr(s"${dom.nodeName} is not a ${ct.runtimeClass}.")

  def liftNode[F[_]](n: dom.Node)(implicit F: ErrorHandler[F]): F[Dom] =
    liftNode(n, identity)

  def liftNode[F[_]](n: dom.Node, enrichErr: String => String)(implicit F: ErrorHandler[F]): F[Dom] =
    n match {
      case e: dom.Element => F pass e
      case x              => F fail enrichErr(s"Not an element: $x")
    }

  private val rootDomFn: DomZipperBase.Layers[Dom] => Dom =
    _.latest.dom

  private def parentElement(el: dom.Element): dom.Element =
    el.parentNode match {
      case e: dom.Element => e
      case _              => null
    }

  @tailrec
  private def isAriaDisabled(cur: dom.Element): Boolean =
    if (cur == null) false
    else Option(cur.getAttribute("aria-disabled")).map(_.trim.toLowerCase) match {
      case Some("true")  => true
      case Some("false") => false
      case _             => isAriaDisabled(parentElement(cur))
    }

  @tailrec
  private def isInDisabledFieldset(child: dom.Element, parent: dom.Element): Boolean =
    if (parent == null) false
    else if (parent.tagName.equalsIgnoreCase("FIELDSET") &&
             (parent.hasAttribute("disabled") || parent.asInstanceOf[js.Dynamic].disabled.asInstanceOf[Any] == true)) {
      val firstLegend = parent.children.iterator.find(_.tagName.equalsIgnoreCase("LEGEND"))
      if (firstLegend.contains(child))
        isInDisabledFieldset(parent, parentElement(parent))
      else
        true
    } else
      isInDisabledFieldset(parent, parentElement(parent))

  @tailrec
  private def isContentEditableAttr(cur: dom.Element): Boolean =
    if (cur == null) false
    else Option(cur.getAttribute("contenteditable")).map(_.trim.toLowerCase) match {
      case Some("" | "true" | "plaintext-only") => true
      case Some("false")                        => false
      case _                                    => isContentEditableAttr(parentElement(cur))
    }

  private def isConnected(el: dom.Element): Boolean =
    el.asInstanceOf[js.Dynamic].isConnected.asInstanceOf[Any] == true

  private def hasLayoutEngine: Boolean = {
    val docEl = dom.window.document.documentElement
    if (docEl == null) false
    else {
      val r = docEl.getBoundingClientRect()
      r.width > 0 || r.height > 0
    }
  }

  private def isVisibleWithLayout(el: dom.Element): Boolean =
    if (!isConnected(el)) false
    else {
      val style = dom.window.getComputedStyle(el)
      if (style == null || style.visibility == "hidden" || style.visibility == "collapse")
        false
      else if (style.display == "contents") {
        var found = false
        var c = el.firstChild
        while (c != null && !found) {
          c match {
            case ce: dom.Element =>
              found = isVisibleWithLayout(ce)
            case _ if c.nodeType == dom.Node.TEXT_NODE =>
              val range = dom.document.createRange()
              range.selectNodeContents(c)
              val r = range.getBoundingClientRect()
              found = r.width > 0 && r.height > 0
            case _ => ()
          }
          c = c.nextSibling
        }
        found
      } else {
        val r = el.getBoundingClientRect()
        r.width > 0 && r.height > 0
      }
    }

  private def isVisibleWithoutLayout(el: dom.Element, rootEl: dom.Element): Boolean =
    if (isConnected(rootEl) && !isConnected(el))
      false
    else if (el.tagName.equalsIgnoreCase("INPUT") &&
             Option(el.getAttribute("type")).exists(_.trim.equalsIgnoreCase("hidden")))
      false
    else {
      val ownStyle = dom.window.getComputedStyle(el)
      if (ownStyle != null && (ownStyle.visibility == "hidden" || ownStyle.visibility == "collapse"))
        false
      else {
        @tailrec
        def loop(cur: dom.Element): Boolean =
          if (cur == null) true
          else if (cur.hasAttribute("hidden")) false
          else {
            val s = dom.window.getComputedStyle(cur)
            if (s != null && s.display == "none") false
            else loop(parentElement(cur))
          }
        loop(el)
      }
    }

  final class Constructors[F[_]](implicit F: ErrorHandler[F]) {

    def root(implicit $: CssSelEngine, scrub: HtmlScrub): DomZipperJsF[F, Dom] =
      apply("window.document.children(0)", dom.window.document.children(0))

    def body(implicit $: CssSelEngine, scrub: HtmlScrub): DomZipperJsF[F, Dom] =
      apply("window.document.body", dom.window.document.body)

    def apply(dom: Dom)(implicit $: CssSelEngine, scrub: HtmlScrub): DomZipperJsF[F, Dom] =
      apply("<provided>", dom)

    def apply(name: String, dom: Dom)(implicit $: CssSelEngine, scrub: HtmlScrub): DomZipperJsF[F, Dom] =
      new DomZipperJsF(DomZipperBase.Layers init Layer(name, "", dom), rootDomFn)

    def failBy[G[_]: ErrorHandler]: Constructors[G]   = new Constructors
    def failToOption: Constructors[Option           ] = failBy(ErrorHandler.ReturnOption)
    def failToEither: Constructors[Either[String, *]] = failBy(ErrorHandler.ReturnEither)

    type DomCollection [      C[_], A] = DomZipperJsF.DomCollection[F, C, A]
    type DomCollectionF[G[_], C[_], A] = DomZipperJsF.DomCollection[G, C, A]
  }
}

import DomZipperJsF.{CssSelEngine, Dom, liftNode, rootDomFn, safeCastDom}

final class DomZipperJsF[F[_], A](override protected val layers: DomZipperBase.Layers[Dom],
                                  override protected val peek: DomZipperBase.Layers[Dom] => A
                                )(implicit
                                  override protected val $: CssSelEngine,
                                  override protected[domzipper] val htmlScrub: HtmlScrub,
                                  override protected val F: ErrorHandler[F]
                                ) extends DomZipperBase.WithStore[F, Dom, A, DomZipperJsF] {

  override protected def newStore[B](pos: Pos, peek: Peek[B]): DomZipperJsF[F, B] =
    new DomZipperJsF(pos, peek)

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
    new DomZipperJsF(layers, rootDomFn)

  override protected def self = this

  protected def copySelf[G[_]](h: HtmlScrub, g: ErrorHandler[G]): DomZipperJsF[G, A] =
    new DomZipperJsF(layers, peek)($, h, g)

  override protected def _parent: F[Dom] =
    liftNode(dom.parentNode, enrichErr(_))

  override protected[domzipper] def _outerHTML: String =
    dynamicString(_.outerHTML)

  override protected[domzipper] def _innerHTML: String =
    dynamicString(_.innerHTML)

  private def childIterator: Iterator[Dom] =
    dom.children.iterator

  override protected def rawChildren: CssSelResult[Dom] =
    childIterator.toVector

  override protected def rawChildren(sel: String): CssSelResult[Dom] = {
    val results = runCssQuery(sel)
    if (results.isEmpty)
      Vector.empty
    else {
      val all = results.toSet
      childIterator.filter(all.contains).toVector
    }
  }

  override def matches(css: String): F[Boolean] =
    F.attempt(dom.matches(css))

  override def getAttribute(name: String): Option[String] =
    Option(dom.attributes.getNamedItem(name)).map(_.value)

  override def tagName: String =
    dom.tagName

  override def innerText: String =
    dom.textContent.trim

  override def textContent: String =
    Option(dom.textContent).getOrElse("")

  override def checked: F[Boolean] =
    dynamicMethod[Boolean](_.checked) orFail enrichErr(s".checked failed on $dom.")

  override def disabled: F[Boolean] = {
    val propDisabled = dynamicMethod[Boolean](_.disabled).getOrElse(false)
    dom.tagName.toUpperCase match {
      case "BUTTON" | "INPUT" | "SELECT" | "TEXTAREA" | "FIELDSET" =>
        F pass (propDisabled || DomZipperJsF.isInDisabledFieldset(dom, DomZipperJsF.parentElement(dom)) || DomZipperJsF.isAriaDisabled(dom))
      case "OPTION" =>
        val optgroupDisabled = Option(DomZipperJsF.parentElement(dom)).exists(p =>
          p.tagName.equalsIgnoreCase("OPTGROUP") &&
            (p.hasAttribute("disabled") || p.asInstanceOf[js.Dynamic].disabled.asInstanceOf[Any] == true))
        F pass (propDisabled || optgroupDisabled || DomZipperJsF.isAriaDisabled(dom))
      case "OPTGROUP" =>
        F pass (propDisabled || DomZipperJsF.isAriaDisabled(dom))
      case "A" | "AREA" if dom.hasAttribute("href") =>
        F pass DomZipperJsF.isAriaDisabled(dom)
      case _ =>
        val role = Option(dom.getAttribute("role")).fold("")(_.trim.toLowerCase)
        F pass (DomZipper.AriaDisabledRoles.contains(role) && DomZipperJsF.isAriaDisabled(dom))
    }
  }

  override def classes: Set[String] = {
    val c = dom.classList
    (0 until c.length).iterator.map(c.apply).toSet
  }

  override def value: F[String] =
    dynamicMethod[Any](_.value).map(_.toString) orFail enrichErr(s".value failed on $dom.")

  override def readOnly: F[Boolean] =
    dynamicMethod[Boolean](_.readOnly) orFail enrichErr(s".readOnly failed on $dom.")

  override def editable: F[Boolean] = {
    def isDisabledCtrl: Boolean =
      dynamicMethod[Boolean](_.disabled).getOrElse(false) ||
        DomZipperJsF.isInDisabledFieldset(dom, DomZipperJsF.parentElement(dom)) ||
        DomZipperJsF.isAriaDisabled(dom)
    def isAriaReadOnly: Boolean =
      Option(dom.getAttribute("aria-readonly")).exists(_.trim.equalsIgnoreCase("true"))

    dom.tagName.toUpperCase match {
      case "INPUT" | "TEXTAREA" =>
        val isReadOnly = dynamicMethod[Boolean](_.readOnly).getOrElse(false) || isAriaReadOnly
        F pass (!isDisabledCtrl && !isReadOnly)
      case "SELECT" =>
        F pass (!isDisabledCtrl && !isAriaReadOnly)
      case _ =>
        val role = Option(dom.getAttribute("role")).fold("")(_.trim.toLowerCase)
        if (DomZipper.AriaEditableRoles.contains(role))
          F pass (!DomZipperJsF.isAriaDisabled(dom) && !isAriaReadOnly)
        else {
          val contentEditable = dynamicMethod[Boolean](_.isContentEditable)
            .getOrElse(DomZipperJsF.isContentEditableAttr(dom))
          if (contentEditable)
            F pass true
          else
            F fail enrichErr(s".editable failed on $dom.")
        }
    }
  }

  override def visible: F[Boolean] =
    F pass {
      if (DomZipperJsF.hasLayoutEngine)
        DomZipperJsF.isVisibleWithLayout(dom)
      else
        DomZipperJsF.isVisibleWithoutLayout(dom, layers.all.head.dom)
    }

  override protected def _ancestor(sel: String): Option[Dom] =
    Option(dom.closest(sel))

  /** Cast DOM to [[js.Dynamic]] and invoke a method expected to return `B` if successful. */
  def dynamicMethod[B](f: js.Dynamic => Any): Option[B] = {
    val raw = f(dom.asInstanceOf[js.Dynamic])
    if (raw == null || js.isUndefined(raw)) None else Some(raw.asInstanceOf[B])
  }

  /** Cast DOM to [[js.Dynamic]], invoke a method, return the result as a `String`. */
  def dynamicString(f: js.Dynamic => Any): String =
    dynamicMethod[Any](f).fold("undefined")(_.toString)

  def domAs[D <: Dom](implicit ct: ClassTag[D]): F[D] =
    safeCastDom[F, D](dom, enrichErr(_))

  def domAsHtml: F[html.Element] =
    domAs[html.Element]

  def domAsButton: F[html.Button] =
    domAs[html.Button]

  def domAsInput: F[html.Input] =
    domAs[html.Input]

  def domAsTextArea: F[html.TextArea] =
    domAs[html.TextArea]

  def forceDomAs[D <: Dom]: D =
    dom.asInstanceOf[D]
}

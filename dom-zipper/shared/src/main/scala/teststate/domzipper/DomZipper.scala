package teststate.domzipper

import teststate.domzipper.DomZipper._
import teststate.domzipper.ErrorHandler.{ErrorHandlerResultOps, Id}

trait DomZipper[F[_], Dom, A, Self[G[_], B] <: DomZipper[G, Dom, B, Self]] {

  // ====================
  // Self & configuration
  // ====================

  protected def self: Self[F, A]

  protected implicit def F: ErrorHandler[F]

  protected[domzipper] def htmlScrub: HtmlScrub

  def scrubHtml(f: HtmlScrub): Self[F, A]

  final def scrubHtml(f: String => String): Self[F, A] =
    scrubHtml(HtmlScrub(f))

  def failBy[G[_]](g: ErrorHandler[G]): Self[G, A]

  final def failToOption: Self[Option           , A] = failBy(ErrorHandler.ReturnOption)
  final def failToEither: Self[Either[String, *], A] = failBy(ErrorHandler.ReturnEither)
  final def throwErrors : Self[Id               , A] = failBy(ErrorHandler.Throw)

  def isCapable(c: DomZipper.Capability): Boolean

  def describe: String

  @deprecated("Use .describe", "2.3.0")
  final def describeLoc: String = describe

  def enrichErr(msg: String): String

  // =========
  // Utilities
  // =========

  /** To ensure that DOM doesn't change in the middle of an observation, use this pattern:
    *
    * {{{
    *   class Obs($: DomZipper) {
    *
    *     // Before making any observations...
    *     private val checkConsistency = $.startConsistencyCheck()
    *
    *     // ... obs here ...
    *
    *     // After making all observations...
    *     checkConsistency()
    *   }
    * }}}
    *
    * (This assumes you're using ErrorHandler.Throw)
    */
  def startConsistencyCheck(): () => F[Unit] = {
    val initial = outerHTML
    () => {
      val current = outerHTML
      if (initial == current)
        F.pass(())
      else
        F.fail(
          s"""
            |Inconsistency detected.
            |
            |Initial HTML:
            |$initial
            |
            |Current HTML:
            |$current
          """.stripMargin.trim)
    }
  }

  /** To ensure that DOM doesn't change in the middle of an observation, replace code like...
    *
    * {{{
    *   new Obs($)
    * }}}
    *
    * ...with code like...
    *
    * {{{
    *   $.ensureConsistency(new Obs(_))
    * }}}
    */
  final def ensureConsistency[B](f: this.type => B): F[B] = {
    val checkConsistency = startConsistencyCheck()
    for {
      b <- F.attempt(f(this))
      _ <- checkConsistency()
    } yield b
  }

  final def prepare[B](f: Self[F, A] => B): () => B =
    () => f(self)

  // =================
  // Comonad and focus
  // =================

  def extract: A

  def map[B](f: A => B): Self[F, B]

  def extend[B](f: Self[F, A] => B): Self[F, B]

  def duplicate: Self[F, Self[F, A]]

  def unmap:  Self[F, Dom]

  // =======
  // Descent
  // =======

  def apply(name: String, sel: String, which: MofN): F[Self[F, A]]
  def child(name: String, sel: String, which: MofN): F[Self[F, A]]

  final def apply(sel: String)              : F[Self[F, A]] = apply("", sel)
  final def apply(sel: String, which: MofN) : F[Self[F, A]] = apply("", sel, which)
  final def apply(name: String, sel: String): F[Self[F, A]] = apply(name, sel, MofN.Sole)

  final def child(sel: String)              : F[Self[F, A]] = child("", sel)
  final def child(which: MofN = MofN.Sole)  : F[Self[F, A]] = child("", which)
  final def child(sel: String, which: MofN) : F[Self[F, A]] = child("", sel, which)
  final def child(name: String, sel: String): F[Self[F, A]] = child(name, sel, MofN.Sole)

  // ====================
  // DOM & DOM inspection
  // ====================

  def parent: F[Self[F, A]]

  def dom: Dom

  protected[domzipper] def _outerHTML: String
  protected[domzipper] def _innerHTML: String

  def matches(css: String): F[Boolean]

  def getAttribute(name: String): Option[String]

  def tagName: String

  def innerText: String

  /**
   * Returns the raw text content of the node and its descendants (DOM `Node.textContent`), including hidden elements
   * and preserving whitespace.
   *
   * @since 3.3.0
   */
  def textContent: String

  def checked: F[Boolean]

  def classes: Set[String]

  /**
   * Checks whether the element is disabled (via native `disabled`, ancestor `<fieldset disabled>` / `<optgroup disabled>`,
   * or `aria-disabled="true"` on form controls and ARIA roles that support it).
   *
   * @since 3.3.0
   */
  def disabled: F[Boolean]

  /** @since 3.3.0 */
  final def enabled: F[Boolean] =
    F.map(disabled)(!_)

  def value: F[String]

  final def needAttribute(name: String): F[String] =
    F.option(getAttribute(name), enrichErr(s"$tagName doesn't have attribute $name"))

  final def outerHTML: String = htmlScrub run _outerHTML
  final def innerHTML: String = htmlScrub run _innerHTML

  def collect01(sel: String): DomCollection[Self, F, Option, Dom, A]
  def collect0n(sel: String): DomCollection[Self, F, Vector, Dom, A]
  def collect1n(sel: String): DomCollection[Self, F, Vector, Dom, A]

  def children01: DomCollection[Self, F, Option, Dom, A]
  def children0n: DomCollection[Self, F, Vector, Dom, A]
  def children1n: DomCollection[Self, F, Vector, Dom, A]

  def children01(sel: String): DomCollection[Self, F, Option, Dom, A]
  def children0n(sel: String): DomCollection[Self, F, Vector, Dom, A]
  def children1n(sel: String): DomCollection[Self, F, Vector, Dom, A]

  final def editables01 = collect01(EditableSel)
  final def editables0n = collect0n(EditableSel)
  final def editables1n = collect1n(EditableSel)

  def count(sel: String): Int =
    collect0n(sel).size

  def exists(sel: String): Boolean =
    collect0n(sel).nonEmpty

  def exists(sel: String, suchThat: Self[F, A] => Boolean): Boolean =
    collect0n(sel).rawResults.exists(suchThat)

  def findSelfOrChildWithAttribute(attr: String): F[Option[Self[F, A]]] =
    getAttribute(attr) match {
      case None    => collect01(s"*[$attr]").zippers
      case Some(_) => F pass Some(self)
    }

  private[domzipper] def selectHasDefaultOption: Boolean =
    getAttribute("multiple").isEmpty &&
      getAttribute("size").forall(_.trim.toIntOption.forall(_ <= 1))

  /** The currently selected option in a &lt;select&gt; dropdown. */
  def selectedOption: F[DomCollection[Self, F, Option, Dom, A]] =
    tagName.toUpperCase match {
      case "SELECT" =>
        if (isCapable(DomZipper.Capability.Selected))
          F pass collect01("option:checked")
        else {
          val c = collect01("option[selected]")
          val c2 =
            if (c.isEmpty && selectHasDefaultOption) {
              val all = collect0n("option:not([disabled])")
              if (all.isEmpty)
                c
              else
                new DomCollection[Self, F, Option, Dom, A](
                  all.enrichErr,
                  all.rawResults.take(1),
                  None,
                  F.C01
                )
            } else
              c
          F pass c2
        }
      case x =>
        F fail enrichErr(s"<$x> is not a <SELECT>")
    }

  /** The text value of the currently selected option in a &lt;select&gt; dropdown. */
  def selectedOptionText: F[Option[String]] =
    selectedOption.flatMap(_.map(_.innerText))

  /**
   * Find the first descendant that matches the given CSS selector and satisfies the given predicate.
   * Fails if not exactly one match is found.
   *
   * Convenience method for `collect1n(sel).filter(f).singleton`.
   *
   * @since 3.3.0
   */
  def apply(sel: String, f: Self[F, A] => Boolean): F[Self[F, A]] =
    collect1n(sel).filter(f).singleton

  /**
   * Find the first child that matches the given CSS selector and satisfies the given predicate.
   * Fails if not exactly one match is found.
   *
   * Convenience method for `children1n(sel).filter(f).singleton`.
   *
   * @since 3.3.0
   */
  def child(sel: String, f: Self[F, A] => Boolean): F[Self[F, A]] =
    children1n(sel).filter(f).singleton

  /**
   * Find the first descendant that matches the given CSS selector and satisfies the given predicate.
   *
   * Convenience method for `collect0n(sel).filter(f).collect01.zippers`.
   *
   * @since 3.3.0
   */
  def find(sel: String, f: Self[F, A] => Boolean): F[Option[Self[F, A]]] =
    collect0n(sel).filter(f).collect01.zippers

  /**
   * Find the first child that matches the given CSS selector and satisfies the given predicate.
   *
   * Convenience method for `children0n(sel).filter(f).collect01.zippers`.
   *
   * @since 3.3.0
   */
  def findChild(sel: String, f: Self[F, A] => Boolean): F[Option[Self[F, A]]] =
    children0n(sel).filter(f).collect01.zippers

  /**
   * Checks the DOM's readOnly property. Fails if the DOM type doesn't support it.
   *
   * @since 3.3.0
   */
  def readOnly: F[Boolean]

  /**
   * Checks whether the element is editable (enabled and not read-only) for form controls (`<input>`, `<textarea>`,
   * `<select>`), `[contenteditable]` elements, and ARIA editable roles.
   * Fails if the DOM type doesn't support editability.
   *
   * @since 3.3.0
   */
  def editable: F[Boolean]

  /**
   * Checks whether the element is visible (connected, non-empty bounding box on browser backends, not hidden via
   * `display: none`, `visibility: hidden`/`collapse`, `[hidden]`, or `<input type="hidden">`).
   * Note: `opacity: 0` is considered visible (matching Playwright).
   *
   * @since 3.3.0
   */
  def visible: F[Boolean]

  /** @since 3.3.0 */
  final def hidden: F[Boolean] =
    F.map(visible)(!_)

  /**
   * Returns the element's computed WAI-ARIA role (explicit `role` attribute or implicit HTML-AAM role), or `None` if
   * the element has no semantic role (e.g. `generic`, `none`, `presentation`, or plain `<div>`/`<span>`).
   *
   * @since 3.3.0
   */
  def ariaRole: Option[String] =
    DomZipper.computeAriaRole(tagName, getAttribute)

  /**
   * Traverses the element and its parents (heading toward the document root) until it finds a node that matches the
   * specified CSS selector.
   *
   * @return an error unless a match is found
   * @since 3.3.0
   */
  def ancestor(sel: String): F[Self[F, A]]

  /**
   * Traverses the element and its parents (heading toward the document root) until it finds a node that matches the
   * specified CSS selector.
   *
   * @return an error unless a match is found
   * @since 3.3.0
   */
  @deprecated("Use .ancestor", "3.3.0")
  final def closest(sel: String): F[Self[F, A]] =
    ancestor(sel)
}

// =====================================================================================================================

object DomZipper {

  final case class CssSelEngine[I, O](run: (String, I) => CssSelResult[O]) extends AnyVal

  type CssSelResult[O] = Vector[O]

  def displayNameAndSel(name: String, sel: String): String =
    (Option(name).filter(_.nonEmpty), Option(sel).filter(_.nonEmpty)) match {
      case (Some(n), Some(s)) => s"$n [$s]"
      case (None, Some(s)) => s
      case (Some(n), None) => n
      case (None, None) => "?"
    }

  final case class Layer[A](name: String, sel: String, dom: A) {
    def display: String =
      displayNameAndSel(name, sel)
  }

  /** A CSS selector that finds any currently editable DOM. */
  val EditableSel: String =
    List("input", "textarea", "select")
      .map(_ + ":not([disabled])") // :not(:read-only) | Firefox errors out when :read-only is used
      .mkString(",")

  // ===================================================================================================================

  final class DomCollection[Z[f[_], a] <: DomZipper[f, Dom, a, Z], F[_], C[_], Dom, A](
      private[domzipper] val enrichErr : String => String,
      private[domzipper] val rawResults: Vector[Z[F, A]],
                             filterFn  : Option[Z[F, A] => Boolean],
      private[domzipper] val C         : DomCollection.Container[F, C],
                             prevCheck : Option[() => F[Unit]] = None)
      (implicit val F: ErrorHandler[F]) {

    private lazy val result: Vector[Z[F, A]] =
      filterFn match {
        case None    => rawResults
        case Some(f) => rawResults.filter(f)
      }

    private def validateRaw: F[Unit] =
      prevCheck match {
        case None    => F.map(C(enrichErr, rawResults))(_ => ())
        case Some(p) => F.flatMap(p())(_ => F.map(C(enrichErr, rawResults))(_ => ()))
      }

    private def fail[B](errMsg: String): F[B] =
      F fail enrichErr(errMsg)

    def isEmpty: Boolean =
      result.isEmpty

    def nonEmpty: Boolean =
      !isEmpty

    def size: Int =
      result.length

    def zippers: F[C[Z[F, A]]] =
      if (filterFn.isEmpty)
        prevCheck match {
          case None    => C(enrichErr, rawResults)
          case Some(p) => F.flatMap(p())(_ => C(enrichErr, rawResults))
        }
      else
        F.flatMap(validateRaw)(_ => C(enrichErr, result))

    def map[B](f: Z[F, A] => B): F[C[B]] =
      F.map(zippers)(C.map(_)(f))

    @deprecated("Use .map", "2.2.0")
    def mapZippers[B](f: Z[F, A] => B): F[C[B]] =
      map(f)

    def traverse[B](f: Z[F, A] => F[B]): F[C[B]] =
      F.flatMap(zippers)(C.traverse(_)(f))

    def doms: F[C[Dom]] =
      map(_.dom)

    def mapDoms[B](f: Dom => B): F[C[B]] =
      map(z => f(z.dom))

    def traverseDoms[B](f: Dom => F[B]): F[C[B]] =
      traverse(z => f(z.dom))

    def extracts: F[C[A]] =
      map(_.extract)

    def mapExtracts[B](f: A => B): F[C[B]] =
      map(z => f(z.extract))

    def traverseExtracts[B](f: A => F[B]): F[C[B]] =
      traverse(z => f(z.extract))

    def filter(f: Z[F, A] => Boolean): DomCollection[Z, F, C, Dom, A] = {
      val f2: Z[F, A] => Boolean = filterFn.fold(f)(f0 => z => f0(z) && f(z))
      new DomCollection(enrichErr, rawResults, Some(f2), C, prevCheck)
    }

    def singleton: F[Z[F, A]] =
      F.flatMap(validateRaw)(_ =>
        if (size == 1)
          F pass result.head
        else
          fail(s"Expected exactly 1 result but have $size.")
      )

    def headOption: Option[Z[F, A]] =
      result.headOption

    def lastOption: Option[Z[F, A]] =
      result.lastOption

    def head: F[Z[F, A]] =
      F.flatMap(validateRaw)(_ =>
        if (result.isEmpty)
          fail("You called .head but collection is empty.")
        else
          F pass result.head
      )

    def last: F[Z[F, A]] =
      F.flatMap(validateRaw)(_ =>
        if (result.isEmpty)
          fail("You called .last but collection is empty.")
        else
          F pass result.last
      )

    def outerHTMLs: F[C[String]] = map(_.outerHTML)
    def innerHTMLs: F[C[String]] = map(_.innerHTML)
    def innerTexts: F[C[String]] = map(_.innerText)

    /** @since 3.3.0 */
    def textContents: F[C[String]] = map(_.textContent)

    private def nextPrevCheck: Option[() => F[Unit]] =
      if (prevCheck.isEmpty && (C eq F.C0N))
        None
      else
        Some(() => validateRaw)

    def collect01 = new DomCollection[Z, F, Option, Dom, A](enrichErr, result, None, F.C01, nextPrevCheck)
    def collect0n = new DomCollection[Z, F, Vector, Dom, A](enrichErr, result, None, F.C0N, nextPrevCheck)
    def collect1n = new DomCollection[Z, F, Vector, Dom, A](enrichErr, result, None, F.C1N, nextPrevCheck)
  }

  // ===================================================================================================================

  object DomCollection {

    def apply[Z[f[_], a] <: DomZipper[f, D, a, Z], F[_], C[_], D, A, B](sel: String,
                                                                        enrichErr : String => String,
                                                                        rawResults: Vector[A],
                                                                        C: Container[F, C])
                                                                       (addLayer: Layer[A] => Z[F, B])
                                                                       (implicit F: ErrorHandler[F]): DomCollection[Z, F, C, D, B] =
      new DomCollection[Z, F, C, D, B](
        e => enrichErr(s"Query failed: [$sel]. $e"),
        rawResults.map(a => addLayer(Layer("collect", sel, a))),
        None,
        C)

    trait Container[F[_], C[_]] {
      def apply[A](enrichErr: String => String, es: CssSelResult[A]): F[C[A]]
      def map[A, B](c: C[A])(f: A => B): C[B]
      def traverse[A, B](c: C[A])(f: A => F[B]): F[C[B]]
    }

    final class Container01[F[_]](implicit F: ErrorHandler[F]) extends Container[F, Option] {
      override def apply[A](enrichErr: String => String, es: CssSelResult[A]) =
        es.length match {
          case 0 => F pass None
          case 1 => F pass Some(es.head)
          case n => F fail enrichErr(s"Expected [0,1] results, not $n.")
        }
      override def map[A, B](c: Option[A])(f: A => B) =
        c map f
      override def traverse[A, B](c: Option[A])(f: A => F[B]): F[Option[B]] =
        c match {
          case Some(a) => F.map(f(a))(Some(_))
          case None    => F pass None
        }
    }

    final class Container0N[F[_]](implicit F: ErrorHandler[F]) extends Container[F, Vector] {
      override def apply[A](enrichErr: String => String, es: CssSelResult[A]) =
        F pass es
      override def map[A, B](c: Vector[A])(f: A => B) =
        c map f
      override def traverse[A, B](c: Vector[A])(f: A => F[B]): F[Vector[B]] =
        vectorTraverse(c)(f)
    }

    final class Container1N[F[_]](implicit F: ErrorHandler[F]) extends Container[F, Vector] {
      override def apply[A](enrichErr: String => String, es: CssSelResult[A]) =
        if (es.isEmpty)
          F fail enrichErr("Expected [1,n] results, not 0.")
        else
          F pass es
      override def map[A, B](c: Vector[A])(f: A => B) =
        c map f
      override def traverse[A, B](c: Vector[A])(f: A => F[B]): F[Vector[B]] =
        vectorTraverse(c)(f)
    }

    private def vectorTraverse[F[_], A, B](c: Vector[A])(f: A => F[B])(implicit F: ErrorHandler[F]): F[Vector[B]] =
      if (c.isEmpty)
        F.pass(Vector.empty)
      else {
        type Res = scala.collection.mutable.Builder[B, Vector[B]]
        val builder: Res = Vector.newBuilder[B]
        builder.sizeHint(c.length)
        val r = c.foldLeft(F.pass(builder))((acc, a) => F.flatMap(acc)(bs => F.map(f(a))(b => (bs += b): Res)))
        F.map(r)(_.result())
      }

  }

  // ===================================================================================================================

  sealed trait Capability
  object Capability {

    /** The capability to check whether the element is checked (for checkboxes and radio buttons). */
    case object Checked extends Capability

    /** The capability to check whether the element is disabled. */
    case object Disabled extends Capability

    /** The capability to check whether the element is editable. */
    case object Editable extends Capability

    /** The capability to check whether a field's readOnly property. */
    case object ReadOnly extends Capability

    /** The capability to check whether a select's option is selected. */
    case object Selected extends Capability

    /** The capability to check whether the element has a value (for input fields). */
    case object Value extends Capability

    /** The capability to check whether the element is visible. */
    case object Visible extends Capability

    val all: List[Capability] =
      Checked :: Disabled :: Editable :: ReadOnly :: Selected :: Value :: Visible :: Nil
  }

  private[domzipper] val AriaEditableRoles: Set[String] =
    Set(
      "checkbox", "combobox", "grid", "gridcell", "listbox", "radiogroup",
      "slider", "spinbutton", "textbox", "columnheader", "rowheader",
      "searchbox", "switch", "treegrid"
    )

  private[domzipper] val AriaDisabledRoles: Set[String] =
    AriaEditableRoles ++ Set(
      "application", "button", "composite", "group", "input", "link",
      "menu", "menubar", "menuitem", "menuitemcheckbox", "menuitemradio",
      "option", "radio", "row", "scrollbar", "select", "separator",
      "tab", "tablist", "toolbar", "tree", "treeitem"
    )

  private[domzipper] def normalizeAriaRole(role: String): Option[String] =
    Option(role)
      .map(_.trim.toLowerCase)
      .filter(r => r.nonEmpty && r != "generic" && r != "none" && r != "presentation")

  private[domzipper] def computeAriaRole(tagName: String, attr: String => Option[String]): Option[String] = {
    val explicit = attr("role").map(_.trim).filter(_.nonEmpty)
    explicit match {
      case Some(raw) =>
        val first = raw.split("\\s+")(0).toLowerCase
        normalizeAriaRole(first)
      case None =>
        def hasAccessibleName: Boolean =
          attr("aria-label").exists(_.trim.nonEmpty) ||
            attr("aria-labelledby").exists(_.trim.nonEmpty) ||
            attr("title").exists(_.trim.nonEmpty)

        tagName.toUpperCase match {
          case "A" | "AREA" => if (attr("href").isDefined) Some("link") else None
          case "ARTICLE"    => Some("article")
          case "ASIDE"      => Some("complementary")
          case "BUTTON"     => Some("button")
          case "DATALIST"   => Some("listbox")
          case "DD"         => Some("definition")
          case "DETAILS"    => Some("group")
          case "DFN" | "DT" => Some("term")
          case "DIALOG"     => Some("dialog")
          case "FIELDSET"   => Some("group")
          case "FIGURE"     => Some("figure")
          case "FORM"       => Some("form")
          case "H1" | "H2" | "H3" | "H4" | "H5" | "H6" => Some("heading")
          case "HR"         => Some("separator")
          case "IMG"        => if (attr("alt").contains("") && !hasAccessibleName) None else Some("img")
          case "INPUT" =>
            attr("type").map(_.trim.toLowerCase).getOrElse("text") match {
              case "button" | "image" | "reset" | "submit" => Some("button")
              case "checkbox"                              => Some("checkbox")
              case "radio"                                 => Some("radio")
              case "number"                                => Some("spinbutton")
              case "range"                                 => Some("slider")
              case "search"                                => if (attr("list").isDefined) Some("combobox") else Some("searchbox")
              case "hidden" | "password" | "color"
                 | "date" | "datetime-local" | "file"
                 | "month" | "time" | "week"               => None
              case _                                       => if (attr("list").isDefined) Some("combobox") else Some("textbox")
            }
          case "LI"                        => Some("listitem")
          case "MAIN"                      => Some("main")
          case "MATH"                      => Some("math")
          case "MENU" | "OL" | "UL"        => Some("list")
          case "METER"                     => Some("meter")
          case "NAV"                       => Some("navigation")
          case "OPTGROUP"                  => Some("group")
          case "OPTION"                    => Some("option")
          case "OUTPUT"                    => Some("status")
          case "PROGRESS"                  => Some("progressbar")
          case "SEARCH"                    => Some("search")
          case "SECTION"                   => if (hasAccessibleName) Some("region") else None
          case "SELECT" =>
            val isListbox = attr("multiple").isDefined ||
              attr("size").exists(s => scala.util.Try(s.trim.toInt).toOption.exists(_ > 1))
            if (isListbox) Some("listbox") else Some("combobox")
          case "SUMMARY"                   => Some("button")
          case "TABLE"                     => Some("table")
          case "TBODY" | "TFOOT" | "THEAD" => Some("rowgroup")
          case "TD"                        => Some("cell")
          case "TEXTAREA"                  => Some("textbox")
          case "TH"                        => Some("columnheader")
          case "TR"                        => Some("row")
          case _                           => None
        }
    }
  }
}

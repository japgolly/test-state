package teststate.domzipper

import teststate.domzipper.DomZipper._
import teststate.domzipper.DomZipperBase._

trait DomZipperBase[F[_], Dom, A, Self[G[_], B] <: DomZipperBase[G, Dom, B, Self]] extends DomZipper[F, Dom, A, Self] {
  import DomCollection.Container

  // ====================
  // Self & configuration
  // ====================

  final override def describe: String =
    s"DESC: ${layers.all.iterator.map(_.display) mkString " -> "}\nHTML: $outerHTML"

  protected def copySelf[G[_]](h: HtmlScrub, g: ErrorHandler[G]): Self[G, A]

  protected implicit val $: CssSelEngine[Dom, Dom]

  /** oldest to newest; furthest to closest. */
  protected val layers: DomZipperBase.Layers[Dom]

  protected[domzipper] def addLayer(nextLayer: Layer[Dom]): Self[F, A]

  final override def scrubHtml(f: HtmlScrub): Self[F, A] =
    copySelf(htmlScrub >> f, F)

  final override def failBy[G[_]](g: ErrorHandler[G]): Self[G, A] =
    copySelf(htmlScrub, g)

  override def enrichErr(msg: String): String =
    msg + "\n" + describe

  // =======
  // Descent
  // =======

  final protected def runCssQuery(sel: String): CssSelResult[Dom] =
    $.run(sel, dom)

  private def selectOne(name: String, desc: String, results: CssSelResult[Dom], which: MofN): F[Self[F, A]] =
    if (results.length != which.n)
      F fail {
        val q = Option(name).filter(_.nonEmpty).fold("Q")(_ + " q")
        enrichErr(s"${q}uery failed: [$desc]. Expected ${which.n} results, not ${results.length}.")
      }
    else
      F pass {
        val nextDom = results(which.m - 1)
        val nextLayer = Layer(name, desc, nextDom)
        addLayer(nextLayer)
      }

  final override def apply(name: String, sel: String, which: MofN): F[Self[F, A]] =
    selectOne(name, sel, runCssQuery(sel), which)

  final override def child(name: String, sel: String, which: MofN): F[Self[F, A]] =
    if (sel.isEmpty)
      selectOne(name, ">*", rawChildren, which)
    else
      selectOne(name, cssPrepend_>(sel), rawChildren(sel), which)

  // ====================
  // DOM & DOM inspection
  // ====================

  protected def _parent: F[Dom]

  final lazy val parent: F[Self[F, A]] =
    F.map(_parent)(dom => addLayer(Layer("parent", ":parent", dom)))

  final override def dom: Dom = layers.latest.dom

  protected[domzipper] def _outerHTML: String
  protected[domzipper] def _innerHTML: String

  final protected def newDomCollection[C[_]](desc: String, result: CssSelResult[Dom], C: Container[F, C]): DomCollection[Self, F, C, Dom, A] =
    DomCollection[Self, F, C, Dom, Dom, A](desc, enrichErr, result, C)(addLayer)

  protected def rawChildren: CssSelResult[Dom]
  protected def rawChildren(sel: String): CssSelResult[Dom]

  protected def collect[C[_]](sel: String, C: Container[F, C]): DomCollection[Self, F, C, Dom, A] =
    newDomCollection(sel, runCssQuery(sel), C)

  protected def collectChildren[C[_]](desc: String, C: Container[F, C]): DomCollection[Self, F, C, Dom, A] =
    newDomCollection(desc, rawChildren, C)

  protected def collectChildren[C[_]](desc: String, sel: String, C: Container[F, C]): DomCollection[Self, F, C, Dom, A] =
    newDomCollection(desc, rawChildren(sel), C)

  final override def collect01(sel: String): DomCollection[Self, F, Option, Dom, A] = collect(sel, F.C01)
  final override def collect0n(sel: String): DomCollection[Self, F, Vector, Dom, A] = collect(sel, F.C0N)
  final override def collect1n(sel: String): DomCollection[Self, F, Vector, Dom, A] = collect(sel, F.C1N)

  final override def children01: DomCollection[Self, F, Option, Dom, A] = collectChildren(">*", F.C01)
  final override def children0n: DomCollection[Self, F, Vector, Dom, A] = collectChildren(">*", F.C0N)
  final override def children1n: DomCollection[Self, F, Vector, Dom, A] = collectChildren(">*", F.C1N)

  final override def children01(sel: String): DomCollection[Self, F, Option, Dom, A] = collectChildren(cssPrepend_>(sel), sel, F.C01)
  final override def children0n(sel: String): DomCollection[Self, F, Vector, Dom, A] = collectChildren(cssPrepend_>(sel), sel, F.C0N)
  final override def children1n(sel: String): DomCollection[Self, F, Vector, Dom, A] = collectChildren(cssPrepend_>(sel), sel, F.C1N)

  final override def count(sel: String): Int =
    runCssQuery(sel).length

  final override def exists(sel: String): Boolean =
    runCssQuery(sel).nonEmpty

  final override def exists(sel: String, suchThat: Self[F, A] => Boolean): Boolean =
    runCssQuery(sel).exists(dom => suchThat(addLayer(Layer("collect", sel, dom))))

  override def selectedOption: F[DomCollection[Self, F, Option, Dom, A]] =
    tagName.toUpperCase match {
      case "SELECT" =>
        if (isCapable(DomZipper.Capability.Selected))
          F pass collect01("option:checked")
        else {
          val sel = "option[selected]"
          val results = runCssQuery(sel)
          val selected =
            if (results.isEmpty && selectHasDefaultOption) {
              val all = runCssQuery("option:not([disabled])")
              if (all.nonEmpty) Vector(all.head) else Vector.empty
            } else
              results
          F pass newDomCollection(sel, selected, F.C01)
        }
      case x =>
        F fail enrichErr(s"<$x> is not a <SELECT>")
    }

  final override def ancestor(sel: String): F[Self[F, A]] =
    F.flatMap(F.attempt(_ancestor(sel))) {
      case Some(a) => F pass addLayer(Layer("ancestor", s":ancestor($sel)", a))
      case None    => F fail enrichErr(s".ancestor($sel) returned no results.")
    }

  protected def _ancestor(sel: String): Option[Dom]
}

object DomZipperBase {
  private val cssCondStart = "(^|, *)".r
  private def cssPrepend_>(a: String) = cssCondStart.replaceAllIn(a, "$1> ")

  trait Store[F[_], Dom, A, Self[G[_], B] <: Store[G, Dom, B, Self]] extends DomZipper[F, Dom, A, Self] {
    protected type Pos
    protected def pos: Pos
    protected def peek: Peek[A]
    protected def newStore[B](pos: Pos, peek: Peek[B]): Self[F, B]

    protected final type Peek[B] = Pos => B

    protected final def newStore[B](peek: Peek[B]): Self[F, B] =
      newStore(pos, peek)

    // =================
    // Comonad and focus
    // =================

    override final def extract: A =
      peek(pos)

    override final def map[B](f: A => B): Self[F, B] =
      newStore(f compose peek)

    override final def duplicate: Self[F, Self[F, A]] =
      newStore(newStore(_, peek))

    override final def extend[B](f: Self[F, A] => B): Self[F, B] =
      duplicate.map(f)
  }

  trait WithStore[F[_], Dom, A, Self[G[_], B] <: WithStore[G, Dom, B, Self]] extends DomZipperBase[F, Dom, A, Self]
      with Store[F, Dom, A, Self] {
    override final protected type Pos = Layers[Dom]
    override final protected def pos = layers
    override final protected[domzipper] def addLayer(n: Layer[Dom]) = newStore(layers add n, peek)
  }

  final case class Layers[Dom](init: Vector[Layer[Dom]], last: Layer[Dom]) {
    def all = init :+ last
    @inline def latest = last
    def add(l: Layer[Dom]) = Layers(all, l)
  }
  object Layers {
    def init[Dom](l: Layer[Dom]) = Layers(Vector.empty, l)
  }
}

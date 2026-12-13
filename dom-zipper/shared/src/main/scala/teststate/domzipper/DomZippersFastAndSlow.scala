package teststate.domzipper

import teststate.domzipper.ErrorHandler._

/** Fusion of two DomZippers over identical content.
  *
  * One zipper ("fast") is used for all of the inspection,
  * the other zipper ("slow") is used when real DOM is needed.
  *
  * @since 2.3.0
  */
sealed trait DomZippersFastAndSlow[F[_], Dom, A] extends DomZipperBase.Store[F, Dom, A, ({ type L[X[_], Y] = DomZippersFastAndSlow[X, Dom, Y] })#L] {
  import DomZipper.DomCollection
  import DomZippersFastAndSlow.FastAndSlow

  override protected implicit def F: ErrorHandler[F] = pos.F

  override protected final type Pos = FastAndSlow[F, FastF, FX, FD, SlowF, SX, SD]
  protected type FX
  protected type SX
  protected type FD
  protected type SD
  protected type FastF[f[_], a] <: DomZipper[f, FX, a, FastF]
  protected type SlowF[f[_], a] <: DomZipper[f, SX, a, SlowF]
  protected val pos: Pos
  import pos.{fast, slow, Fast, Slow}

  protected val peek: Peek[A]

  protected val isCapableFn: DomZipper.Capability => Boolean
  override final def isCapable(c: DomZipper.Capability) = isCapableFn(c)

  protected val toDom: (() => F[SD]) => Dom

  override final def failBy[G[_]](g: ErrorHandler[G]): DomZippersFastAndSlow[G, Dom, A] = {
    val f = F
    val p = peek
    val td = toDom
    pos.failBy(g).toDomZipperWithDom[Dom, A](
      d => td(() => g.trans(f)(d())),
      posG => p(posG.failBy(f))
    )
  }

  private def bimap(f: Fast => Fast, s: Slow => Slow): DomZippersFastAndSlow[F, Dom, A] =
    pos.bimap(f, s).toDomZipperWithDom(toDom, peek)

  private def bimapF(f: Fast => F[Fast], s: Slow => F[Slow]): F[DomZippersFastAndSlow[F, Dom, A]] =
    pos.bimapF(f, s).map(_.toDomZipperWithDom(toDom, peek))

  private def cmap[C[_]](runF: Fast => DomCollection[FastF, F, C, FX, FD],
                         runS: Slow => DomCollection[SlowF, F, C, SX, SD]) = {
    val colF = runF(fast)
    val C = colF.C
    val rawResults = pos.isSlowOnly match {
      case Some(ev) =>
        colF.rawResults.map(f =>
          FastAndSlow[F, FastF, FX, FD, SlowF, SX, SD](f, () => F.pass(ev(f)), isCapableFn, pos.isSlowOnly).toDomZipperWithDom(toDom, peek))
      case None =>
        lazy val colS = slow().map(runS)
        Vector.tabulate(colF.size) { i =>
          val f = colF.rawResults(i)
          lazy val s = colS.flatMap { cs =>
            F.flatMap(cs.zippers) { _ =>
              val rs = cs.rawResults
              if (rs.isDefinedAt(i))
                F.pass(rs(i))
              else
                F.fail[Slow](cs.enrichErr(s"Inconsistency detected: element $i missing in slow DOM (found ${rs.length})."))
            }
          }
          FastAndSlow[F, FastF, FX, FD, SlowF, SX, SD](f, () => s, isCapableFn).toDomZipperWithDom(toDom, peek)
        }
    }
    new DomCollection[({ type L[X[_], Y] = DomZippersFastAndSlow[X, Dom, Y] })#L, F, C, Dom, A](
      enrichErr  = colF.enrichErr,
      rawResults = rawResults,
      filterFn   = None,
      C          = C
    )
  }

  /** Drops the fast DomZipper and uses the slow one exclusively. */
  def slowOnly(): F[DomZippersFastAndSlow[F, Dom, Dom]] =
    pos.slowOnly().map(p => p.toDomZipperWithDom[Dom, Dom](toDom, toDom compose p.rootRomFn))

  override final protected def newStore[B](pos: FastAndSlow[F, FastF, FX, FD, SlowF, SX, SD], peek: Peek[B]) =
    pos.toDomZipperWithDom(toDom, peek)

  override final def dom = toDom(pos.rootRomFn(pos))

  override final def unmap = pos.toDomZipperWithDom[Dom, Dom](toDom, toDom compose pos.rootRomFn)

  override def describe = fast.describe

  protected override def self = this

  protected[domzipper] def htmlScrub = fast.htmlScrub

  override def scrubHtml(f: HtmlScrub) =
    bimap(_.scrubHtml(f), _.scrubHtml(f))

  override def startConsistencyCheck(): () => F[Unit] = {
    val c = slow().map(_.startConsistencyCheck())
    () => c.flatMap(_())
  }

  override protected[domzipper] def _outerHTML = fast._outerHTML
  override protected[domzipper] def _innerHTML = fast._innerHTML

  override def matches     (css: String)  = fast.matches(css)
  override def getAttribute(name: String) = fast.getAttribute(name)

  override def tagName     = fast.tagName
  override def innerText   = fast.innerText
  override def textContent = fast.textContent
  override def classes     = fast.classes
  override def ariaRole    = fast.ariaRole

  override def value =
    if (fast.isCapable(DomZipper.Capability.Value))
      fast.value
    else
      F.flatMap(slow())(_.value)

  override def checked =
    if (fast.isCapable(DomZipper.Capability.Checked))
      fast.checked
    else
      F.flatMap(fast.matches("input[type=checkbox], input[type=radio]")) {
        case true  => F.flatMap(slow())(_.checked)
        case false => fast.checked
      }

  override def disabled =
    if (fast.isCapable(DomZipper.Capability.Disabled))
      fast.disabled
    else
      F.flatMap(slow())(_.disabled)

  override def selectedOption =
    tagName.toUpperCase match {
      case "SELECT" =>
        if (fast.isCapable(DomZipper.Capability.Selected) || pos.isSlowOnly.isDefined)
          super.selectedOption
        else {
          type Res = DomCollection[({ type L[X[_], Y] = DomZippersFastAndSlow[X, Dom, Y] })#L, F, Option, Dom, A]
          F.flatMap(slow()) { s =>
            F.flatMap(s.selectedOption) { selCol =>
              F.flatMap(selCol.zippers) {
                case Some(sel) =>
                  val allSlow = s.collect0n("option").rawResults
                  val idx = allSlow.indexWhere(_.extract == sel.extract)
                  val fastCol = fast.collect0n("option")
                  if (idx >= 0 && fastCol.rawResults.isDefinedAt(idx)) {
                    val pair = FastAndSlow[F, FastF, FX, FD, SlowF, SX, SD](fastCol.rawResults(idx), () => F.pass(sel), isCapableFn).toDomZipperWithDom(toDom, peek)
                    F.pass[Res](new DomCollection[({ type L[X[_], Y] = DomZippersFastAndSlow[X, Dom, Y] })#L, F, Option, Dom, A](
                      enrichErr  = fastCol.enrichErr,
                      rawResults = Vector(pair),
                      filterFn   = None,
                      C          = F.C01
                    ))
                  } else
                    F.fail[Res](enrichErr(s"Inconsistency detected: selected option not found in fast DOM (index $idx, fast has ${fastCol.rawResults.length} options)."))
                case None =>
                  F.pass[Res](new DomCollection[({ type L[X[_], Y] = DomZippersFastAndSlow[X, Dom, Y] })#L, F, Option, Dom, A](
                    enrichErr  = e => enrichErr(s"Query failed: [option:checked]. $e"),
                    rawResults = Vector.empty,
                    filterFn   = None,
                    C          = F.C01
                  ))
              }
            }
          }
        }
      case x =>
        F fail enrichErr(s"<$x> is not a <SELECT>")
    }

  override def parent: F[DomZippersFastAndSlow[F, Dom, A]] =
    bimapF(_.parent, _.parent)

  override def apply(name: String, sel: String, which: MofN): F[DomZippersFastAndSlow[F, Dom, A]] =
    bimapF(_(name, sel, which), _(name, sel, which))

  override def child(name: String, sel: String, which: MofN): F[DomZippersFastAndSlow[F, Dom, A]] =
    bimapF(_.child(name, sel, which), _.child(name, sel, which))

  override def collect01(sel: String) = cmap(_.collect01(sel), _.collect01(sel))
  override def collect0n(sel: String) = cmap(_.collect0n(sel), _.collect0n(sel))
  override def collect1n(sel: String) = cmap(_.collect1n(sel), _.collect1n(sel))

  override def children01(sel: String) = cmap(_.children01(sel), _.children01(sel))
  override def children0n(sel: String) = cmap(_.children0n(sel), _.children0n(sel))
  override def children1n(sel: String) = cmap(_.children1n(sel), _.children1n(sel))

  override def children01 = cmap(_.children01, _.children01)
  override def children0n = cmap(_.children0n, _.children0n)
  override def children1n = cmap(_.children1n, _.children1n)

  override def count(sel: String): Int =
    fast.count(sel)

  override def exists(sel: String): Boolean =
    fast.exists(sel)

  override def enrichErr(msg: String) = fast.enrichErr(msg)

  override def readOnly =
    if (fast.isCapable(DomZipper.Capability.ReadOnly))
      fast.readOnly
    else
      F.flatMap(slow())(_.readOnly)

  override def editable =
    if (fast.isCapable(DomZipper.Capability.Editable))
      fast.editable
    else
      F.flatMap(slow())(_.editable)

  override def visible =
    if (fast.isCapable(DomZipper.Capability.Visible))
      fast.visible
    else
      F.flatMap(slow())(_.visible)

  override def ancestor(sel: String): F[DomZippersFastAndSlow[F, Dom, A]] =
    bimapF(_.ancestor(sel), _.ancestor(sel))
}

// =====================================================================================================================

object DomZippersFastAndSlow {

  type AtHome[F[_], A] = DomZippersFastAndSlow[F, () => F[A], () => F[A]]

  type DomCollection[F[_], C[_], Dom, A] = DomZipper.DomCollection[({ type L[X[_], Y] = DomZippersFastAndSlow[X, () => F[Dom], Y] })#L, F, C, () => F[Dom], A]

  def apply[F[_],
            Fast[f[_], a] <: DomZipper[f, FX, a, Fast], FX, FD,
            Slow[f[_], a] <: DomZipper[f, SX, a, Slow], SX, SD]
            (fast: Fast[F, FD], slow: Slow[F, SD])
            (implicit F: ErrorHandler[F]): AtHome[F, SD] = {
    val capabilities = DomZipper.Capability.all.filter(c => fast.isCapable(c) || slow.isCapable(c))
    FastAndSlow[F, Fast, FX, FD, Slow, SX, SD](fast, () => F.pass(slow), capabilities.contains).toDomZipperRoot
  }

  sealed trait SameZipper[FastF[f[_], a], FD, SlowF[f[_], a], SD] {
    def apply[H[_]](f: FastF[H, FD]): SlowF[H, SD]
  }
  object SameZipper {
    def refl[Z[f[_], a], A]: SameZipper[Z, A, Z, A] =
      new SameZipper[Z, A, Z, A] {
        override def apply[H[_]](f: Z[H, A]): Z[H, A] = f
      }
  }

  /** Uses the given zipper exclusively without duplicating queries. */
  def slowOnly[F[_], Z[f[_], a] <: DomZipper[f, D, a, Z], D, A](slow: Z[F, A])(implicit F: ErrorHandler[F]): AtHome[F, A] =
    FastAndSlow[F, Z, D, A, Z, D, A](slow, () => F.pass(slow), slow.isCapable, Some(SameZipper.refl)).toDomZipperRoot

  final case class FastAndSlow[F[_],
                               FastF[f[_], a] <: DomZipper[f, FX, a, FastF], FX, FD,
                               SlowF[f[_], a] <: DomZipper[f, SX, a, SlowF], SX, SD
                             ](fast: FastF[F, FD],
                               slow: () => F[SlowF[F, SD]],
                               isCapableFn: DomZipper.Capability => Boolean,
                               isSlowOnly: Option[SameZipper[FastF, FD, SlowF, SD]] = None)
                              (implicit val F: ErrorHandler[F]) {

    type Fast = FastF[F, FD]
    type Slow = SlowF[F, SD]
    type Dom = () => F[SD]

    def failBy[G[_]](g: ErrorHandler[G]): FastAndSlow[G, FastF, FX, FD, SlowF, SX, SD] = {
      val f2: FastF[G, FD] = fast.failBy(g)
      isSlowOnly match {
        case Some(ev) =>
          FastAndSlow[G, FastF, FX, FD, SlowF, SX, SD](f2, () => g.pass(ev(f2)), isCapableFn, isSlowOnly)(g)
        case None =>
          lazy val s2: G[SlowF[G, SD]] = g.map(F.trans(g)(slow()))(_.failBy(g))
          FastAndSlow[G, FastF, FX, FD, SlowF, SX, SD](f2, () => s2, isCapableFn, None)(g)
      }
    }

    def bimap(f: Fast => Fast, s: Slow => Slow): FastAndSlow[F, FastF, FX, FD, SlowF, SX, SD] = {
      val f2 = f(fast)
      val s2: () => F[Slow] = isSlowOnly match {
        case Some(ev) => () => F.pass(ev(f2))
        case None     => lazy val ss = slow().map(s); () => ss
      }
      FastAndSlow[F, FastF, FX, FD, SlowF, SX, SD](f2, s2, isCapableFn, isSlowOnly)
    }

    def bimapF(f: Fast => F[Fast], s: Slow => F[Slow]): F[FastAndSlow[F, FastF, FX, FD, SlowF, SX, SD]] =
      isSlowOnly match {
        case Some(ev) =>
          f(fast).map(f2 => FastAndSlow[F, FastF, FX, FD, SlowF, SX, SD](f2, () => F.pass(ev(f2)), isCapableFn, isSlowOnly))
        case None =>
          lazy val ss = slow().flatMap(s)
          f(fast).map(FastAndSlow[F, FastF, FX, FD, SlowF, SX, SD](_, () => ss, isCapableFn))
      }

    val rootRomFn: FastAndSlow[F, FastF, FX, FD, SlowF, SX, SD] => Dom =
      f => () => f.slow().map(_.extract)

    def toDomZipper[A](f: FastAndSlow[F, FastF, FX, FD, SlowF, SX, SD] => A): DomZippersFastAndSlow[F, Dom, A] =
      toDomZipperWithDom[Dom, A](identity, f)

    def toDomZipperWithDom[Dom2, A](toDomFn: Dom => Dom2, f: FastAndSlow[F, FastF, FX, FD, SlowF, SX, SD] => A): DomZippersFastAndSlow[F, Dom2, A] = {
      type _FastF[f[_], a] = FastF[f, a]
      type _SlowF[f[_], a] = SlowF[f, a]
      type _FX = FX
      type _SX = SX
      type _FD = FD
      type _SD = SD
      new DomZippersFastAndSlow[F, Dom2, A] {
        override protected type FastF[f[_], a] = _FastF[f, a]
        override protected type SlowF[f[_], a] = _SlowF[f, a]
        override protected type FX = _FX
        override protected type SX = _SX
        override protected type FD = _FD
        override protected type SD = _SD
        override protected val pos = FastAndSlow.this
        override protected val peek = f
        override protected val isCapableFn = FastAndSlow.this.isCapableFn
        override protected val toDom = toDomFn
      }
    }

    def toDomZipperRoot = toDomZipper(rootRomFn)

    def slowOnly(): F[FastAndSlow[F, SlowF, SX, SD, SlowF, SX, SD]] =
      slow().map(s => FastAndSlow(s, () => F.pass(s), s.isCapable, Some(SameZipper.refl)))
  }

}

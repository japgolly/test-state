package teststate

import nyaya.gen._
import nyaya.test.Settings
import teststate.Exports._
import teststate.NyayaSupport._
import teststate.data.ROS

trait NyayaSupport {
  implicit def toDslNyayaOps[F[_], R, O, S, E](dsl: Dsl[F, R, O, S, E]): DslNyayaOps[F, R, O, S, E] =
    new DslNyayaOps(dsl)
}

object NyayaSupport extends NyayaSupport {

  private def newGenCtx(s: Settings): GenCtx = {
    val ctx = GenCtx(s.genSize, ThreadNumber(0))
    s.seed.foreach(ctx.setSeed)
    ctx
  }

  final class DslNyayaOps[F[_], R, O, S, E](private val dsl: Dsl[F, R, O, S, E]) extends AnyVal with Dsl.Types[F, R, O, S, E] {
    def genActions(name: ActionName)(g: Gen[Actions])(implicit s: Settings): Actions =
      NyayaSupport.genActions(g)(name)(s)

    def genActionsBy(name: ActionName)(g: ROS => Gen[Actions])(implicit s: Settings): Actions = {
      val total = s.sampleSize.value
      val stepSeeds: Array[Long] = s.seed match {
        case Some(seed) =>
          val base = GenCtx(s.genSize, ThreadNumber(0))
          base.setSeed(seed)
          Array.fill(math.max(0, total))(base.rnd.nextLong())
        case None => null
      }
      (1 to total)
        .iterator
        .map { idx =>
          val stepName = name.map(_.map(s"[$idx/$total] " + _))
          dsl.chooseAction(stepName) { ros =>
            val ctx = GenCtx(s.genSize, ThreadNumber(0))
            if (stepSeeds ne null) ctx.setSeed(stepSeeds(idx - 1))
            g(ros)
              .run(ctx)
              .groupIfMultipleByLen(_.toString + " generated actions.")
              .nameMod(n => s"[$idx/$total] ${n.value}")
          }
        }
        .combine
        .group(name)
    }
  }

  def genActions[F[_], R, O, S, E](g: Gen[Actions[F, R, O, S, E]])(name: NameFn[ROS[R, O, S]])(implicit s: Settings): Actions[F, R, O, S, E] =
    g.samplesUsing(newGenCtx(s))
      .take(s.sampleSize.value)
      .map(_.groupIfMultipleByLen(_.toString + " generated actions."))
      .zipWithIndex
      .map(x => x._1.nameMod(n => s"[${x._2 + 1}/${s.sampleSize.value}] ${n.value}"))
      .combine
      .group(name)
}

@deprecated("Use NyayaSuport", "3.2.0")
trait ExtNyaya extends NyayaSupport

@deprecated("Use NyayaSuport", "3.2.0")
object ExtNyaya extends ExtNyaya

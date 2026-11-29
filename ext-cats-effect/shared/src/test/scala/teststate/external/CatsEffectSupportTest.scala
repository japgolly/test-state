package teststate.external

object TestState
  extends teststate.Exports
  with teststate.CatsEffectSupport

object CompilationTest {
  import TestState._

  val ioDsl = Dsl.io[Unit, Unit, Unit]
}

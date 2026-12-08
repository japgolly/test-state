package teststate.domzipper.playwright

import teststate.domzipper.ErrorHandler.{Id, Throw}
import teststate.domzipper._
import teststate.domzipper.playwright.DomZipperPlaywrightF.Dom

trait Exports extends SharedExports {

  final type DomZipperPlaywrightF[F[_], A]   = teststate.domzipper.playwright.DomZipperPlaywrightF[F, A]

  final type DomZipperPlaywright             = DomZipperPlaywrightF[Id, Dom]
  final val  DomZipperPlaywright             = new DomZipperPlaywrightF.Constructors[Id]()(Throw)
}

object Exports extends Exports

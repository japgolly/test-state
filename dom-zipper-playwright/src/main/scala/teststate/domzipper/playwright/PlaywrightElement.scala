package teststate.domzipper.playwright

import com.microsoft.playwright.Locator
import scala.jdk.CollectionConverters._

object PlaywrightElement {
  private[playwright] val whitespaceRegex = "\\s+".r.pattern
}

final case class PlaywrightElement(locator: Locator) {
  assert(locator.count() == 1,
    s"Locator [$locator] must point to exactly one element, but points to ${locator.count()} elements.")

  def children(sel: String = "*"): Vector[PlaywrightElement] =
    locator.locator("css=>" + sel).all().asScala.iterator.map(PlaywrightElement.apply).toVector

  def classNames(): Vector[String] =
    locator.getAttribute("class") match {
      case null => Vector.empty
      case s    => PlaywrightElement.whitespaceRegex.split(s).filter(_.nonEmpty).toVector
    }

  def parent(): Option[PlaywrightElement] = {
    val p = locator.locator("xpath=..")
    Option.unless(p.count() == 0)(PlaywrightElement(p))
  }

  def outerHTML(): String =
    locator.evaluate("el => el.outerHTML").asInstanceOf[String]

  def tagName(): String =
    locator.evaluate("el => el.tagName").asInstanceOf[String]

  def matches(sel: String): Boolean =
    locator.evaluate("(el, sel) => el.matches(sel)", sel).asInstanceOf[Boolean]
}

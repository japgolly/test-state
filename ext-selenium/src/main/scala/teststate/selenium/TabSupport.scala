package teststate.selenium

import org.openqa.selenium.{WebDriver, WindowType}

/** A means of managing tabs in a browser. */
trait TabSupport[-D <: WebDriver] {

  type TabHandle

  /** Handle of the currently active tab. */
  def active()(implicit driver: D): TabHandle

  /** Opens a new tab. It will be the active tab upon return. */
  def open(root: TabHandle)(implicit driver: D): TabHandle

  /** Make the specified tab active (i.e. on with focus). */
  def activate(tab: TabHandle)(implicit driver: D): Unit

  /** Closes the currently active tab. */
  def closeActive()(implicit driver: D): Unit
}

object TabSupport {

  implicit object Default extends TabSupport[WebDriver] {
    override final type TabHandle = String

    override def active()(implicit driver: WebDriver): TabHandle =
      driver.getWindowHandle

    override def open(root: TabHandle)(implicit driver: WebDriver): TabHandle = {
      activate(root)
      driver.switchTo().newWindow(WindowType.TAB).getWindowHandle
    }

    override def activate(tab: TabHandle)(implicit driver: WebDriver): Unit = {
      val actual = driver.switchTo().window(tab).getWindowHandle
      assert(actual == tab, "Failed to switch tabs.")
    }

    override def closeActive()(implicit driver: WebDriver): Unit = {
      val expect = driver.getWindowHandles.size - 1
      driver.close()
      if (expect > 0) {
        val after = driver.getWindowHandles.size
        assert(after == expect, s"Failed to close tab. Expected tab count to become $expect, but is instead $after")
      }
    }
  }

}
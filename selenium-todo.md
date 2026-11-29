# Selenium 4 Upgrade Follow-ups

1. **Use Selenium 4's native tab API in `TabSupport`** (`ext-selenium/src/main/scala/teststate/selenium/TabSupport.scala`)
   - Replace the Selenium 3 JS workarounds (`window.open()` / `window.close()` and window-handle diffing) with W3C-standard `driver.switchTo().newWindow(WindowType.TAB)` and `driver.close()`.
   - Provide a single generic `TabSupport[WebDriver]` so `MultiBrowser` and `MultiTab` work out of the box with any `WebDriver` (`RemoteWebDriver`, `EdgeDriver`, `SafariDriver`, abstract `WebDriver`, etc.).
   - Update the outdated Scaladoc comment (`"Selenium lacks this functionality directly."`).

2. **Move browser driver dependencies on `extSelenium` to `% Test`** (`project/Build.scala`, lines 239–248)
   - Once `TabSupport` works generically for `WebDriver` instead of concrete `ChromeDriver` / `FirefoxDriver` types, change `Dep.seleniumChrome` and `Dep.seleniumFirefox` in `extSelenium` to `% Test` so downstream users don't transitively pull both Chrome and Firefox drivers + CDP artifacts.

3. **Drop unused `selenium-remote-driver` from `utilSelenium`** (`project/Build.scala`, lines 266–275)
   - `util-selenium/src/main/scala/teststate/selenium/util/SeleniumExt.scala` only uses `org.openqa.selenium._` and `org.openqa.selenium.interactions.Actions`, both of which are in `selenium-api`.
   - Removing `Dep.seleniumRemoteDriver` trims heavy Selenium 4 transitive dependencies (`selenium-http`, `selenium-manager`, `selenium-json`, OpenTelemetry, etc.) for `util-selenium` and `dom-zipper-selenium` consumers.

4. **Use `getDomProperty` for live DOM properties in `DomZipperSeleniumF`** (`dom-zipper-selenium/src/main/scala/teststate/domzipper/selenium/DomZipperSeleniumF.scala`, lines 95–99 & 141–142)
   - Switch `_outerHTML`, `_innerHTML`, and `value` from `getAttribute(...)` to Selenium 4's W3C-native `dom().getDomProperty(...)` (direct W3C endpoint, no JS-atom fallback).
   - Keep `DomZipperSeleniumF.getAttribute(name)` delegating to `dom().getAttribute(name)` to preserve existing attribute-or-property fallback behavior for callers.

5. **Use `getDomProperty` / `getDomAttribute` in `SeleniumExt`** (`util-selenium/src/main/scala/teststate/selenium/util/SeleniumExt.scala`, lines 74–90)
   - Switch `getValue()` and `setValueTo(value)` from `self.getAttribute("value")` to `self.getDomProperty("value")`.
   - Switch `classes()` from `self.getAttribute("class")` to `self.getDomAttribute("class")` (works cleanly on both HTML and SVG elements).

6. **Delete obsolete driver-downloader scripts** (`bin/latest-version-chromedriver`, `bin/latest-version-geckodriver`)
   - `bin/latest-version-chromedriver` queries `chromedriver.storage.googleapis.com`, which was retired after Chrome 114.
   - Neither script is referenced anywhere in the repo or CI, and Selenium 4's built-in Selenium Manager downloads and manages driver binaries automatically.

7. **Update legacy Selenium links in `README.md`** (`README.md`, lines 99 & 105)
   - Change `https://www.seleniumhq.org` to `https://www.selenium.dev/`.

8. **Fix broken example link in `dom-zipper-selenium/README.md`** (`dom-zipper-selenium/README.md`, line 8)
   - Update `../example-selenium` to `../examples/jvm/src/test/scala/teststate/example/selenium/`.

9. **Document Java 11+ requirement in changelog** (`doc/changelog/3.2.0.md`, line 122)
   - Note alongside the Selenium `4.54.0` upgrade that Selenium 4.11+ raises the minimum JVM requirement for the Selenium modules from Java 8 to Java 11+.

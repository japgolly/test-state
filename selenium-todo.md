# Selenium 4 Upgrade Follow-ups

4. **Use `getDomProperty` for live DOM properties in `DomZipperSeleniumF`** (`dom-zipper-selenium/src/main/scala/teststate/domzipper/selenium/DomZipperSeleniumF.scala`, lines 95–99 & 141–142)
   - Switch `_outerHTML`, `_innerHTML`, and `value` from `getAttribute(...)` to Selenium 4's W3C-native `dom().getDomProperty(...)` (direct W3C endpoint, no JS-atom fallback).
   - Keep `DomZipperSeleniumF.getAttribute(name)` delegating to `dom().getAttribute(name)` to preserve existing attribute-or-property fallback behavior for callers.

5. **Use `getDomProperty` / `getDomAttribute` in `SeleniumExt`** (`util-selenium/src/main/scala/teststate/selenium/util/SeleniumExt.scala`, lines 74–90)
   - Switch `getValue()` and `setValueTo(value)` from `self.getAttribute("value")` to `self.getDomProperty("value")`.
   - Switch `classes()` from `self.getAttribute("class")` to `self.getDomAttribute("class")` (works cleanly on both HTML and SVG elements).

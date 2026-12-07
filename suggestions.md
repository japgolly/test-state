# Codebase Audit & Suggestions

A fresh, repository-wide audit of `test-state` covering `core`, `dom-zipper*`, `ext-*`, `util*`, `example-*`, `project/`, `bin/`, and `doc/`. Findings are numbered in priority order from critical bugs down to optimisations, cleanup, and test gaps.

---

## Medium-Severity Bugs, Defects, Build, Scripts & Docs

### 44. Build configuration defects (`sourceMapsToGithub`, `Test / scalacOptions`, `scalafix.sbt`, unused `extCats` dependency, `CI` env var forwarding)
- **Locations:**
  1. `project/Lib.scala:67`: `val a = p.base.toURI.toString.replaceFirst("[^/]+/?$", "")` — For all 5 `crossProject` JS modules (`coreJS`, `domZipperJS`, `extCatsJS`, `extNyayaJS`, `utilJS`), `p.base` is `<repo>/<module>/js` (two levels deep). Stripping only one segment produces 404 GitHub source-map URLs missing `<module>/`.
     - **Fix:** `val a = (LocalRootProject / baseDirectory).value.toURI.toString`.
  2. `project/Build.scala:34, 54`: `Test / scalacOptions --= Seq("-Wvalue-discard", "-Ywarn-dead-code")` — Scala 2 adds `"-Ywarn-value-discard"` (line 34), not `"-Wvalue-discard"`, so value-discard warnings remain enabled in `Test` on Scala 2 while disabled on Scala 3.
     - **Fix:** Include `"-Ywarn-value-discard"` in the `--=` list (or use `"-Wvalue-discard"` in `scalac2Flags`).
  3. `scalafix.sbt:1-8`: Manually adds `"-Yrangepos"` via `ThisBuild / scalacOptions` even though `semanticdbEnabled := true` already adds it on Scala 2 (duplicating `-Yrangepos`), and because `ThisBuild / scalaVersion` stays on Scala 2 unless switched globally, per-project Scala 3 switches inherit unknown flag `-Yrangepos`.
     - **Fix:** Remove lines 1–6, keeping only `ThisBuild / semanticdbEnabled := true`.
  4. `project/Build.scala:198`: `extNyaya` declares `.dependsOn(core, extCats)` even though `ext-nyaya` never references `ExtCats`, publishing a spurious transitive Compile dependency on `ext-cats`.
     - **Fix:** Change to `.dependsOn(core)`.
  5. `project/Build.scala:83`: `Test / javaOptions += ("-DCI=" + System.getProperty("CI", ""))` — `Lib.inCI` reads both `System.getProperty("CI")` and `System.getenv("CI")`, but `testSettingsCI` only forwards the system property. Running `CI=1 sbt test` leaves `TestUtil.CI` as `false` in forked test JVMs.
     - **Fix:** `Test / javaOptions += ("-DCI=" + (if (inCI) "1" else ""))`.

---

## Low-Severity Defects, Cleanup & Test Suite Issues

### 58. Dead code, duplicated code, and build cleanup
- **Locations:**
  1. `core/shared/src/main/scala/teststate/run/Runner.scala:37-40`: `Runner.notRightRight` is unused AND broken (`case x: Right[_] => x.isLeft` is always `false`). Remove or fix (`case Right(x) => x.isLeft`) and `@deprecated`.
  2. `core/shared/src/main/scala/teststate/dsl/CollectionAssertions.scala:259-262`: `ContainsOnly.missing` is unreachable dead code on a `sealed` class with a backwards `B <:< A` bound.
  3. `core/shared/src/main/scala/teststate/core/CheckOps.scala:46-49`: `EitherOsExt` is unused (and its `pmapO` is covariant, opposite to every other `pmapO`).
  4. `core/shared/src/main/scala/teststate/run/Runner.scala:73, 77-78, 413-422`: `Progress.failure`, `Progress.++(Steps)`, `Progress.++(History)` (which drops `s.result` on empty steps), and `runHalfChecks`'s `prepend` parameter are unused.
  5. `ext-selenium/src/main/scala/teststate/selenium/TabSupport.scala:70-92`: `TabSupport.Chrome` and `TabSupport.Firefox` duplicate identical `window.open()` / `window.close()` implementations. Extract `trait TypicalJs[D <: WebDriver with JavascriptExecutor] extends Typical[D]` and extend it from both objects.
  6. `dom-zipper/shared/src/main/scala/teststate/domzipper/DomZipper.scala:392, 409-410`: `DomCollection.Container.get` is completely unused, and `Container01.get` ignores `idx`. Deprecate/remove (or validate `idx == 0` in `Container01.get`).
  7. `dom-zipper/shared/src/main/scala/teststate/domzipper/ErrorHandler.scala:56-59`: `ErrorHandler.Throw.attempt` has a redundant `try pass(a) catch { case NonFatal(t) => throw t }` — simplify to `a`.
  8. `ext-scalajs-react/src/main/scala/teststate/ExtScalaJsReact.scala:21-52`: 32 lines of commented-out dead `executionModalCallback` stub.
  9. `project/Build.scala:60-68, 148, 180, 220, 265, 271, 276`, `project/Lib.scala:3-6, 8, 36-47`, `project/Dependencies.scala:2, 45`, `example-selenium/.../MyTestState.scala:17-18`: duplicate `jsEnv` settings (already set by `testSettings.js`), duplicate `JSDependenciesPlugin` on `exampleReactJS`, unused `Dep.scalaJsReactMonocle`, unnecessary `byScalaVersion`/`addMacroParadisePlugin` (`GenLens` is a `def` macro, not `@Lenses`), unused `Lib.addCommandAliases` (also throws on empty varargs) & `CrossProjectExt`/`CrossProjectExtB`, unused imports in `Lib.scala`/`Dependencies.scala`, and unused `lazy val CI` in `MyTestState.scala`.

---

### 59. Test suite defects and notable coverage gaps
- **Defects in existing tests:**
  1. Duplicate uTest test names:
     - `core/shared/src/test/scala/teststate/OutputTest.scala:474, 482`: both named `"after"` (line 482 tests `checkAround`, intended `"around"`).
     - `core/shared/src/test/scala/teststate/RunnerTest.scala:320, 336`: both named `"action"` (line 336 tests skipping checks on an action).
  2. Unasserted test runs:
     - `core/shared/src/test/scala/teststate/RetryTest.scala:348, 357`: `preCondRetryGroupObsFresh` and `preCondRetrySubTestObsFresh` discard the returned `Report` without `.assert()`.
  3. Stale / assertion-free tests:
     - `dom-zipper-selenium/src/test/scala/teststate/domzipper/selenium/FastDomZipperSeleniumTest.scala:64-68, 176-180`: commented-out `"selectedOption"` test with stale `None` expectation, and `"slowOnlySameShape"` only type-checks `$.slowOnly()` without verifying runtime behavior.
- **High-value coverage gaps (directly corresponding to findings above):**
  - `ExecutionModel.scalaFuture.schedule` when `ec.execute` throws inside a delayed `TimerTask`, plus `ExecutionModel.Immediate`.
  - `Retry.Policy.fixedIntervalWithTimeout` with `now == deadline`, `timeout == Duration.Zero`, and end-to-end via `retryFnI` with a controlled clock.
  - `Retry.Scope.PostConditions` on `Action.Single`, and attempt/retry counts on permanently failing post-action observations.
  - `SubTest.skip` / `SubTest.when(false)`, `choose*` / `dsl.fail` with `.skip` / `.when(false)`, `chooseAction(_ => a1 >> a2) +> check`, `group.pmapR(f).when(guard)`, and `choosePoint.beforeAndAfter` error deduplication.
  - `Dsl.FocusOption` assertions with custom `Display[A]`, `elemChangesBy` with changing before/after `OS`, and `choose*Attempt`/`dsl.fail` contextual names.
  - `Equal.testStateEqualIndexedSeq` (`Vector`) and `Seq` (`List`) in `EqualTest.scala` (currently never exercised); `Contains.Pos`/`Neg`, `ExistenceOfAll.apply`, and multiset `elemChanges` in `CollectionAssertionsTest.scala`.
  - `editables01`/`0n`/`1n` on Jsoup/FastSelenium, `DomCollection.map` on invalid `collect01`, `DomZipperJsF.value` on `<li>`/`<progress>`, `DomZipperJsoupF.value` on `<form>`/`<select>`, `DomZipperSeleniumF.classes` with multiline/tab whitespace, invalid CSS in `matches` under `failToEither`/`failToOption`, `FastDomZipperSelenium.html(driver).parent`, and `selectedOption` on `<select size="3">` / `selectedIndex = -1` / `<select multiple>`.
  - `ExtNyaya` seeded determinism (`Settings().setSeed(...)`).

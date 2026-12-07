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

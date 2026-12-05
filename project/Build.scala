import sbt._
import sbt.Keys._
import org.portablescala.sbtplatformdeps.PlatformDepsPlugin.autoImport._
import org.scalajs.jsdependencies.sbtplugin.JSDependenciesPlugin
import org.scalajs.jsdependencies.sbtplugin.JSDependenciesPlugin.autoImport._
import org.scalajs.jsenv.jsdomnodejs.JSDOMNodeJSEnv
import org.scalajs.sbtplugin.ScalaJSPlugin
import org.scalajs.sbtplugin.ScalaJSPlugin.autoImport._
import sbtcrossproject.CrossPlugin.autoImport.{crossProject, _}
import scalajscrossproject.ScalaJSCrossPlugin.autoImport._
import Dependencies._
import Lib._

object TestState {

  private val ghProject = "test-state"

  private val publicationSettings =
    Lib.publicationSettings(ghProject)

  def scalacCommonFlags = Seq(
    "-deprecation",
    "-unchecked",
    "-feature",
    "-language:postfixOps",
    "-language:implicitConversions",
    "-language:higherKinds",
    "-language:existentials",
    "-Wconf:msg=may.not.be.exhaustive:e"
  )

  def scalac2Flags = Seq(
    "-Ywarn-dead-code",
    "-Ywarn-unused",
    "-Ywarn-value-discard",
  ) ++ (if (inCI) Seq(
    "-opt:l:inline",
    "-opt-inline-from:japgolly.univeq.**",
    "-opt-inline-from:teststate.**",
  ) else Nil)

  def scalac3Flags = Seq(
    "-source:3.0-migration",
    "-Wvalue-discard",
    "-Ykind-projector",
  )

  val commonSettings = ConfigureBoth(
    _.settings(
      scalaVersion          := Ver.scala2,
      crossScalaVersions    := Seq(Ver.scala2, Ver.scala3),
      scalacOptions        ++= scalacCommonFlags,
      scalacOptions        ++= scalac2Flags.filter(_ => scalaVersion.value.startsWith("2")),
      scalacOptions        ++= scalac3Flags.filter(_ => scalaVersion.value.startsWith("3")),
      Test / scalacOptions --= Seq("-Wvalue-discard", "-Ywarn-dead-code"),
      incOptions            := incOptions.value.withLogRecompileOnMacro(false),
      updateOptions         := updateOptions.value.withCachedResolution(true),
      libraryDependencies  ++= Seq(Dep.kindProjector).filterNot(_ => scalaVersion.value.startsWith("3")),
  ))

  def byScalaVersion[A](f: PartialFunction[(Long, Long), Seq[A]]): Def.Initialize[Seq[A]] =
    Def.setting(CrossVersion.partialVersion(scalaVersion.value).flatMap(f.lift).getOrElse(Nil))

  def addMacroParadisePlugin = Def.settings(
    Seq(
      scalacOptions ++= byScalaVersion {
        case (2, 13) => Seq("-Ymacro-annotations")
      }.value
    ))

  def testSettings = ConfigureBoth(
    _.settings(
      libraryDependencies ++= Seq(
        Dep.utest            .value % Test,
        Dep.microlibsTestUtil.value % Test,
      ),
      testFrameworks += new TestFramework("utest.runner.Framework")))
    .jsConfigure(
      _.settings(Test / jsEnv := new JSDOMNodeJSEnv))

  def testSettingsCI =
    testSettings.jvmConfigure(_.settings(
      Test / fork := true,
      Test / javaOptions += ("-DCI=" + System.getProperty("CI", ""))))

  // ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

  lazy val root =
    Project("root", file("."))
      .configure(commonSettings.jvm, preventPublication)
      .aggregate(rootJVM, rootJS)

  lazy val rootJVM =
    Project("JVM", file(".rootJVM"))
      .configure(commonSettings.jvm, preventPublication)
      .aggregate(
        benchmark,
        coreJVM,
        domZipperJsoup,
        domZipperJVM,
        domZipperPlaywright,
        domZipperSelenium,
        extCatsJVM,
        extCatsEffectJVM,
        extNyayaJVM,
        extSelenium,
        extZioJVM,
        examplesJVM,
        utilJVM,
        utilSelenium,
      )

  lazy val rootJS =
    Project("JS", file(".rootJS"))
      .configure(commonSettings.jvm, preventPublication)
      .aggregate(
        coreJS,
        domZipperJS,
        domZipperSizzle,
        extCatsJS,
        extCatsEffectJS,
        extNyayaJS,
        extScalaJsReact,
        extZioJS,
        examplesJS,
        utilJS
      )

  // ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

  lazy val coreJVM = core.jvm
  lazy val coreJS  = core.js
  lazy val core = crossProject(JSPlatform, JVMPlatform)
    .configureCross(commonSettings, publicationSettings)
    .dependsOn(util)
    .configureCross(testSettings)
    .settings(
      libraryDependencies ++= Seq(
        Dep.microlibsNameFn.value,
        Dep.univEq         .value,
        Dep.nyayaGen       .value % Test,
        Dep.nyayaProp      .value % Test,
        Dep.nyayaTest      .value % Test,
    ))
    .jsSettings(
      libraryDependencies += Dep.scalaJsJavaTime.value % Test)

  lazy val domZipperJVM = domZipper.jvm
  lazy val domZipperJS  = domZipper.js
  lazy val domZipper = crossProject(JSPlatform, JVMPlatform)
    .in(file("dom-zipper"))
    .configureCross(commonSettings, publicationSettings, testSettings)
    .dependsOn(util)
    .settings(moduleName := "dom-zipper")
    .jsSettings(
      libraryDependencies += Dep.scalaJsDom.value,
      jsEnv               := new JSDOMNodeJSEnv)

  lazy val domZipperJsoup = project
    .in(file("dom-zipper-jsoup"))
    .configure(commonSettings.jvm, publicationSettings.jvm, testSettingsCI.jvm)
    .dependsOn(domZipperJVM)
    .settings(
      moduleName := "dom-zipper-jsoup",
      libraryDependencies += Dep.jsoup.value)

  lazy val domZipperPlaywright = project
    .in(file("dom-zipper-playwright"))
    .configure(commonSettings.jvm, publicationSettings.jvm, testSettingsCI.jvm)
    .dependsOn(domZipperJVM)
    .settings(
      moduleName := "dom-zipper-playwright",
      libraryDependencies += Dep.playwright.value,
      Test / javaOptions += ("-Dsbt.baseDirectory=" + baseDirectory.value.getAbsolutePath))

  lazy val domZipperSelenium = project
    .in(file("dom-zipper-selenium"))
    .configure(commonSettings.jvm, publicationSettings.jvm, testSettingsCI.jvm)
    .dependsOn(domZipperJVM, utilSelenium, domZipperJsoup)
    .settings(
      moduleName := "dom-zipper-selenium",
      libraryDependencies ++= Seq(
        Dep.seleniumChrome.value % Test,
        Dep.seleniumFirefox.value % Test,
      ),
      Test / javaOptions += ("-Dsbt.baseDirectory=" + baseDirectory.value.getAbsolutePath))

  lazy val domZipperSizzle = project
    .in(file("dom-zipper-sizzle"))
    .enablePlugins(ScalaJSPlugin)
    .enablePlugins(JSDependenciesPlugin)
    .configure(commonSettings.js, publicationSettings.js, testSettings.js)
    .dependsOn(domZipperJS)
    .settings(
      moduleName     := "dom-zipper-sizzle",
      scalacOptions  -= "-Ywarn-dead-code",
      jsDependencies += Dep.sizzle.value,
      jsEnv          := new JSDOMNodeJSEnv)

  lazy val extCatsJVM = extCats.jvm
  lazy val extCatsJS  = extCats.js
  lazy val extCats = crossProject(JSPlatform, JVMPlatform)
    .in(file("ext-cats"))
    .configureCross(commonSettings, publicationSettings)
    .dependsOn(core)
    .configureCross(testSettings)
    .settings(
      moduleName          := "ext-cats",
      libraryDependencies += Dep.cats.value)

  lazy val extCatsEffectJVM = extCatsEffect.jvm
  lazy val extCatsEffectJS  = extCatsEffect.js
  lazy val extCatsEffect = crossProject(JSPlatform, JVMPlatform)
    .in(file("ext-cats-effect"))
    .configureCross(commonSettings, publicationSettings)
    .dependsOn(core)
    .configureCross(testSettings)
    .settings(
      moduleName          := "ext-cats-effect",
      libraryDependencies += Dep.catsEffect.value)

  lazy val extNyayaJVM = extNyaya.jvm
  lazy val extNyayaJS  = extNyaya.js
  lazy val extNyaya = crossProject(JSPlatform, JVMPlatform)
    .in(file("ext-nyaya"))
    .configureCross(commonSettings, publicationSettings)
    .dependsOn(core, extCats)
    .configureCross(testSettings)
    .settings(
      moduleName := "ext-nyaya",
      libraryDependencies ++= Seq(
        Dep.nyayaGen.value,
        Dep.nyayaTest.value,
    )).jsSettings(
      libraryDependencies += Dep.scalaJsJavaTime.value % Test)

  lazy val extScalaJsReact = project
    .in(file("ext-scalajs-react"))
    .enablePlugins(ScalaJSPlugin)
    .configure(commonSettings.js, publicationSettings.js, testSettings.js)
    .dependsOn(coreJS, domZipperJS)
    .settings(
      moduleName := "ext-scalajs-react",
      libraryDependencies ++= Seq(
        Dep.scalaJsReactCore.value,
        Dep.scalaJsReactTest.value,
        Dep.scalaJsJavaTime.value % Test,
      ),
      jsEnv := new JSDOMNodeJSEnv)

  lazy val extSelenium = project
    .in(file("ext-selenium"))
    .configure(commonSettings.jvm, publicationSettings.jvm, testSettingsCI.jvm)
    .dependsOn(coreJVM, utilSelenium)
    .settings(
      moduleName := "ext-selenium",
      libraryDependencies ++= Seq(
        Dep.seleniumChrome.value % Test,
        Dep.seleniumFirefox.value % Test,
    ))

  lazy val extZioJVM = extZio.jvm
  lazy val extZioJS  = extZio.js
  lazy val extZio = crossProject(JSPlatform, JVMPlatform)
    .in(file("ext-zio"))
    .configureCross(commonSettings, publicationSettings)
    .dependsOn(core)
    .configureCross(testSettings)
    .settings(
      moduleName          := "ext-zio",
      libraryDependencies += Dep.zio.value)

  lazy val utilJVM = util.jvm
  lazy val utilJS  = util.js
  lazy val util = crossProject(JSPlatform, JVMPlatform)
    .configureCross(commonSettings, publicationSettings, testSettingsCI)

  lazy val utilSelenium = project
    .in(file("util-selenium"))
    .configure(commonSettings.jvm, publicationSettings.jvm, testSettingsCI.jvm)
    .dependsOn(utilJVM)
    .settings(
      moduleName := "util-selenium",
      libraryDependencies ++= Seq(
        Dep.seleniumApi.value,
    ))

  // ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

  lazy val examplesJVM = examples.jvm
  lazy val examplesJS  = examples.js
  lazy val examples = crossProject(JSPlatform, JVMPlatform)
    .in(file("examples"))
    .jvmConfigure(_
      .configure(commonSettings.jvm, preventPublication, testSettingsCI.jvm)
      .dependsOn(coreJVM, domZipperPlaywright, domZipperSelenium, extSelenium, extCatsEffectJVM)
      .settings(
        libraryDependencies ++= Seq(
          Dep.http4sServer.value,
          Dep.tapirCore.value,
          Dep.tapirHttp4sServer.value,
          Dep.tapirJsonCirce.value,
          Dep.monocleCore.value % Test,
          Dep.monocleMacro.value % Test,
          Dep.seleniumChrome.value % Test,
          Dep.sttpClientCats.value % Test,
          Dep.sttpClientCirce.value % Test,
          Dep.tapirSttpClient.value % Test,
        ),
        addMacroParadisePlugin // For Monocle macros
      )
    ).jsConfigure(_
      .enablePlugins(ScalaJSPlugin)
      .enablePlugins(JSDependenciesPlugin)
      .configure(commonSettings.js, preventPublication, testSettings.js, addReactJsDependencies(Compile))
      .dependsOn(coreJS, domZipperSizzle, extScalaJsReact)
      .settings(
        libraryDependencies ++= Seq(
          Dep.scalaJsReactMonocle.value,
          Dep.monocleCore        .value,
          Dep.monocleMacro       .value,
          Dep.scalaJsJavaTime    .value,
        ),
        addMacroParadisePlugin, // For Monocle macros
      )
    )

  lazy val benchmark = project
    .in(file("benchmark"))
    .configure(commonSettings.jvm, preventPublication)
    .dependsOn(examplesJVM % "compile->test")
    .settings(
      moduleName := "benchmark",
    )
}

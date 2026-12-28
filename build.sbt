import IdeSettings.packagePrefix
import org.scalajs.jsenv.nodejs.NodeJSEnv
import sbtunidoc.ScalaUnidocPlugin

ThisBuild / description :=
  "A common format for text annotated with typed values, such as corrections and translations."

ThisBuild / homepage :=
  Some(uri("https://alecdorrington.com/annotated-text-format"))

ThisBuild / organization         := "com.alecdorrington"
ThisBuild / organizationName     := "Alec Dorrington"
ThisBuild / organizationHomepage := Some(uri("https://alecdorrington.com"))

ThisBuild / versionScheme := Some("strict")

ThisBuild / licenses :=
  List("MIT" -> uri("https://opensource.org/licenses/MIT"))

ThisBuild / developers := List(Developer(
  id = "SgtSwagrid",
  name = "Alec Dorrington",
  email = "alecdorrington@gmail.com",
  url = uri("https://github.com/SgtSwagrid"),
))

val scala3 = "3.9.0"

val projectRoot = "com.alecdorrington.annotatedtextformat"

ThisBuild / scalaVersion := scala3

ThisBuild / scalacOptions ++= Seq(
  "-explain",
  "-explain-types",
  "-explain-cyclic",
  "-deprecation",
  "-feature",
  "-unchecked",
  "-Wunused:all",
)

// Whatever is compiled to JavaScript runs in the Node.js that sbt downloads
// itself (see `ManagedNode`), never in one on the `PATH`.
ThisBuild / jsEnv := Def.uncached {
  val node = ManagedNode.nodeExecutable.value.getAbsolutePath
  NodeJSEnv(NodeJSEnv.Config().withExecutable(node))
}

// The DOM module's tests give their documents a DOM through jsdom, from npm.
Npm.installation

/**
  * Settings of the JVM's side of each matrix: a workaround for an sbt
  * classloader bug where in-process test runs can't see Test-scoped
  * dependencies (NoClassDefFoundError: munit/FunSuite).
  */
val onJvm = Seq(Test / fork := true)

// Every project is named after the library so as not to clash with the
// projects of a build that includes this one by reference. A matrix resolves
// sources against the working directory, which is not this build's base when
// another build includes it by reference, so each names its own. The matrices
// built for both the JVM and JS keep their sources in their packages'
// directories rather than under a package prefix, as IntelliJ never gives one
// to the sources the two share.

/** The format itself: annotated text, its validation, codecs and JSON Schema. */
lazy val `annotated-text-format` = projectMatrix
  .in(file("."))
  .settings(
    sourceDirectory := (ThisBuild / baseDirectory).value / "src",
    Dependencies.circe,
    Dependencies.munit,
  )
  .jvmPlatform(
    scalaVersions = Seq(scala3),
    axisValues = Nil,
    configure = _.dependsOn(Dependencies.cadmus).settings(onJvm),
  )
  .jsPlatform(
    scalaVersions = Seq(scala3),
    axisValues = Nil,
    configure = _.dependsOn(Dependencies.cadmusJs),
  )

/**
  * The interface to large language models: annotations quoted as a model writes
  * them, and anchored to the text.
  */
lazy val `annotated-text-format-llm` = projectMatrix
  .in(file("llm"))
  .dependsOn(`annotated-text-format`)
  .settings(
    sourceDirectory := (ThisBuild / baseDirectory).value / "llm" / "src",
    Dependencies.circe,
    Dependencies.munit,
  )
  .jvmPlatform(
    scalaVersions = Seq(scala3),
    settings = onJvm,
  )
  .jsPlatform(scalaVersions = Seq(scala3))

/** Rendering in the DOM: annotations highlighted in a page's own text. */
lazy val `annotated-text-format-dom` = projectMatrix
  .in(file("dom"))
  .dependsOn(`annotated-text-format`)
  .settings(
    packagePrefix   := s"$projectRoot.dom",
    sourceDirectory := (ThisBuild / baseDirectory).value / "dom" / "src",
    Dependencies.scalajsDom,
    Dependencies.munit,
    Npm.beforeTests,
  )
  .jsPlatform(scalaVersions = Seq(scala3))

lazy val `annotated-text-format-root` = project
  .in(file("."))
  .enablePlugins(ScalaUnidocPlugin)
  .aggregate(
    `annotated-text-format`.projectRefs ++
      `annotated-text-format-llm`.projectRefs ++
      `annotated-text-format-dom`.projectRefs *,
  )
  .settings(
    publish / skip := true,

    // The root shares the core's directory, so must not build its sources.
    Compile / unmanagedSourceDirectories   := Nil,
    Test / unmanagedSourceDirectories      := Nil,
    Compile / unmanagedResourceDirectories := Nil,
    Test / unmanagedResourceDirectories    := Nil,

    // Only the JS side has every module, and the JVM's would document the
    // same sources again.
    ScalaUnidoc / unidoc / unidocProjectFilter := inProjects(
      `annotated-text-format`.js(scala3),
      `annotated-text-format-llm`.js(scala3),
      `annotated-text-format-dom`.js(scala3),
    ),
    // sbt already names the project to Scaladoc, after its artifact, so that
    // name is replaced: an option given twice is warned of.
    ScalaUnidoc / unidoc / scalacOptions ~= { options =>
      val (before, after) = options.span(_ != "-project")
      before ++ Seq("-project", "Annotated Text Format") ++ after.drop(2)
    },
  )

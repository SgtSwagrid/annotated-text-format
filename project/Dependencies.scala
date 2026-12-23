import sbt.*
import sbt.Keys.*

/** The libraries that the modules depend on. */
object Dependencies:

  object V:

    val circe      = "0.14.17"
    val scalajsDom = "2.8.1"
    val munit      = "1.3.7"

    // My own libraries, each built from source at this commit of its repository
    // (see `Sources`). Before a release, each must be the commit of a release.
    val cadmus = "f9aad4c08ad26a9bbae407a877c4212e6a39fd1d"

  lazy val circe = libraryDependencies ++= Seq(
    "io.circe" %% "circe-core"   % V.circe,
    "io.circe" %% "circe-parser" % V.circe % Test,
  )

  /**
    * Reads Scaladoc at compile time, so that schemas are described by it. It is
    * my own library, so it is built from source, at the commit given in `V`.
    */
  lazy val cadmus: ProjectRef =
    Sources.project("SgtSwagrid/cadmus", V.cadmus, "cadmus")

  /** Cadmus as built for JavaScript. */
  lazy val cadmusJs: ProjectRef = Sources.project(
    "SgtSwagrid/cadmus",
    V.cadmus,
    "cadmusJS",
  )

  lazy val scalajsDom = libraryDependencies +=
    "org.scala-js" %% "scalajs-dom" % V.scalajsDom

  lazy val munit = libraryDependencies +=
    "org.scalameta" %% "munit" % V.munit % Test

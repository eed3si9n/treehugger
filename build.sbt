import Common._
import Dependencies._

val scala212      = "2.12.21"
val scala213      = "2.13.18"
val scala3        = "3.3.7"
val scalaVersions = Seq(scala3, scala213, scala212)
ThisBuild / organization := "com.eed3si9n"
ThisBuild / homepage     := Some(uri("http://eed3si9n.com/treehugger"))
ThisBuild / licenses     := Seq(
  "MIT License" -> uri("http://www.opensource.org/licenses/mit-license.php")
)
ThisBuild / description := "a library to code Scala programmatically."
ThisBuild / scalacOptions += "-deprecation"
// sbt 2 runs on JDK 17+; keep the published bytecode and JDK API usage at Java 8
ThisBuild / scalacOptions ++= Seq("-release", "8")

val commonSettings = Seq(
  Test / parallelExecution  := false,
  scalafmtOnCompile         := true,
  console / initialCommands :=
    """import treehugger.forest._
      |import definitions._
      |import treehuggerDSL._""".stripMargin
) ++ sonatypeSettings

lazy val library = (projectMatrix in file("library"))
  .settings(commonSettings)
  .settings(
    name := "treehugger",
    libraryDependencies ++= libDeps.value
  )
  .jvmPlatform(scalaVersions = scalaVersions)
  .nativePlatform(
    scalaVersions = scalaVersions,
    settings = Seq(
      // specs2 4.23.0 for Native depends on test-interface, whose POM declares a strict
      // version scheme, instead of test-interface-sbt-defs. Remove this once a specs2
      // release includes the fix:
      // - https://github.com/etorreborre/specs2/pull/1719 (Scala 2.12, 2.13)
      // - https://github.com/etorreborre/specs2/pull/1720 (Scala 3)
      // See https://github.com/scala-native/scala-native/issues/4844
      libraryDependencySchemes +=
        "org.scala-native" % s"test-interface_${platform.value}_${scalaBinaryVersion.value}" %
          VersionScheme.EarlySemVer
    )
  )

lazy val docs = project
  .in(file("treehugger-docs"))
  .enablePlugins(MdocPlugin)
  .dependsOn(library.jvm(scala212))
  .settings(
    scalaVersion   := scala212,
    publish / skip := true,
    // book.toml reads from here; sbt 2 moved `target` under target/out/
    mdocOut := baseDirectory.value / "target" / "mdoc",
  )

lazy val root = (project in file("."))
  .aggregate(library.projectRefs*)
  .settings(commonSettings)
  .settings(
    name               := "treehugger-root",
    publish / skip     := true,
    crossScalaVersions := Nil,
  )

ThisBuild / publishTo := {
  val centralSnapshots = "https://central.sonatype.com/repository/maven-snapshots/"
  if (version.value.endsWith("-SNAPSHOT")) Some("central-snapshots" at centralSnapshots)
  else localStaging.value
}

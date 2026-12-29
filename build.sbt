import Common._
import Dependencies._

ThisBuild / crossScalaVersions := List("2.12.21", "2.13.18", "3.3.7")
ThisBuild / organization       := "com.eed3si9n"
ThisBuild / homepage           := Some(url("http://eed3si9n.com/treehugger"))
ThisBuild / licenses           := Seq(
  "MIT License" -> url("http://www.opensource.org/licenses/mit-license.php")
)
ThisBuild / description := "a library to code Scala programmatically."
ThisBuild / scalacOptions += "-deprecation"

val commonSettings = Seq(
  Test / parallelExecution  := false,
  scalafmtOnCompile         := true,
  console / initialCommands :=
    """import treehugger.forest._
      |import definitions._
      |import treehuggerDSL._""".stripMargin
) ++ sonatypeSettings

lazy val library = crossProject(JVMPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("library"))
  .settings(commonSettings)
  .settings(
    name := "treehugger",
    libraryDependencies ++= libDeps.value
    // ,sourceDirectory in (Pamflet, pf) := (baseDirectory in ThisBuild).value / "docs"
  )

lazy val libraryJVM    = library.jvm
lazy val libraryNative = library.native

lazy val docs = project
  .in(file("treehugger-docs"))
  .enablePlugins(MdocPlugin)
  .dependsOn(libraryJVM)
  .settings(
    publish / skip     := true,
  )

lazy val root = (project in file("."))
  .aggregate(libraryJVM, libraryNative)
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

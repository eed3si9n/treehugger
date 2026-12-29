import sbt._
import Keys._
import org.portablescala.sbtplatformdeps.PlatformDepsPlugin.autoImport._

object Dependencies {
  val specs2 = Def.setting("org.specs2" %%% "specs2-core" % "4.23.0" % Test)

  val libDeps = Def.setting(
    List(
      specs2.value
    )
  )
}

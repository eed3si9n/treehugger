import sbt._
import Keys._

object Common {

  val sonatypeSettings: Seq[Def.Setting[?]] = Seq(
    pomExtra := (<scm>
        <url>git@github.com:eed3si9n/treehugger.git</url>
        <connection>scm:git:git@github.com:eed3si9n/treehugger.git</connection>
      </scm>
      <developers>
        <developer>
          <id>eed3si9n</id>
          <name>Eugene Yokota</name>
          <url>http://eed3si9n.com</url>
        </developer>
      </developers>),
    publishMavenStyle    := true,
    pomIncludeRepository := { x => false }
  )
}

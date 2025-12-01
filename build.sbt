val scala3Version = "3.7.4"

lazy val root = project
  .in(file("."))
  .settings(
    name := "Advent Of Code",
    version := "0.1.0-SNAPSHOT",

    scalaVersion := scala3Version,

    libraryDependencies += "org.specs2" %% "specs2-core" % "5.7.0" % Test
  )

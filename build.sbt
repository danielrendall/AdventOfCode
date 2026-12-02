val scala3Version = "3.9.0"

lazy val root = project
  .in(file("."))
  .settings(
    name := "Advent Of Code",
    version := "0.1.0-SNAPSHOT",

    scalaVersion := scala3Version,

    scalacOptions ++= Seq("-rewrite", "-source", "3.7-migration", "-deprecation"),

    libraryDependencies += "org.specs2" %% "specs2-core" % "5.11.0" % Test
  )

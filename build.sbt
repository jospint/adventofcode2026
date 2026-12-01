ThisBuild / version := "0.1.0-SNAPSHOT"

ThisBuild / scalaVersion := "3.10.1"

lazy val root = (project in file("."))
  .settings(
    name := "adventofcode2026",
    libraryDependencies += "org.scala-lang.modules" %% "scala-parallel-collections" % "1.3.0",
    libraryDependencies += "org.scala-lang.modules" %% "scala-collection-contrib" % "0.4.0"
  )

scalaVersion := "3.9.0"

lazy val root = rootProject
  .settings(
    name := "Proyecto Final",
    libraryDependencies ++= Seq(
      "org.scala-lang.modules" %% "scala-parallel-collections" % "1.2.0"
    )
  )
ThisBuild / scalaVersion := "3.8.3"

lazy val root = (project in file("."))
  .settings(
    name := "ReadBehind",
    idePackagePrefix := Some("com.matejkala.readbehind"),
    libraryDependencies += "org.scalameta" %% "munit" % "1.0.0" % Test,
  )

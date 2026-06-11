ThisBuild / scalaVersion := "3.8.3"

lazy val root = (project in file("."))
  .settings(
    name := "ReadBehind",
    idePackagePrefix := Some("com.matejkala.readbehind"),
    javacOptions ++= Seq("--release", "25"),
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-core" % "2.13.0",
      "org.typelevel" %% "cats-laws" % "2.13.0" % Test,
      "org.typelevel" %% "discipline-munit" % "2.0.0" % Test,
      "org.scalameta" %% "munit" % "1.0.0" % Test,
      "junit" % "junit" % "4.13.2" % Test,
      "com.github.sbt" % "junit-interface" % "0.13.3" % Test, // replaces novocode; supports JUnit Platform (needed for jqwik)
      "net.jqwik" % "jqwik" % "1.9.1" % Test,
    ),
    testOptions += Tests.Argument(TestFrameworks.JUnit, "-v"),
  )

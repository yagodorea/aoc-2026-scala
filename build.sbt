scalaVersion := "3.9.0"

lazy val root = rootProject
  .settings(
    name := "advent-of-code-2026",
    idePackagePrefix := Some("org.yago.advent"),
    libraryDependencies ++= Seq(
      //You can add library dependencies here, for example,
      //"org.scalatest" %% "scalatest" % "3.2.19" % Test,
      //"org.scalameta" %% "munit" % "1.2.3" % Test
      "org.scalanlp" %% "breeze" % "2.1.0"
    )
  )

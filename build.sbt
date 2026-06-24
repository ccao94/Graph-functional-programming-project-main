val scala3Version = "3.3.7"
val zioVersion = "2.1.26"
val scalaTestVersion = "3.2.20"
val zioJsonVersion = "0.9.2"

lazy val core = project
  .in(file("core"))
  .settings(
    name := "scalaGraph-core",
    version := "0.1.0-SNAPSHOT",

    scalaVersion := scala3Version,

    libraryDependencies ++= Seq(
      "org.scalatest" %% "scalatest" % scalaTestVersion % Test,
      "dev.zio" %% "zio-json" % zioJsonVersion
    )
  )

  lazy val app = project
  .in(file("app"))
  .dependsOn(core)
  .settings(
    name := "scalaGraph-app",
    version := "0.1.0-SNAPSHOT",

    scalaVersion := scala3Version,

    libraryDependencies ++= Seq(
      "dev.zio" %% "zio" % zioVersion
    )
  )

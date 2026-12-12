ThisBuild / version := "0.1.0-SNAPSHOT"

ThisBuild / scalaVersion := "2.13.14"

val spinalVersion = "1.14.2"
val spinalCore = "com.github.spinalhdl" %% "spinalhdl-core" % spinalVersion
val spinalLib = "com.github.spinalhdl" %% "spinalhdl-lib" % spinalVersion
val spinalIdslPlugin = compilerPlugin("com.github.spinalhdl" %% "spinalhdl-idsl-plugin" % spinalVersion)
val scribe = "com.outr" %% "scribe" % "3.10.1"
val scribeFile = "com.outr" %% "scribe-file" % "3.10.1"
val scalacheck = "org.scalacheck" %% "scalacheck" % "1.14.1" //% "test"
val scalatest = "org.scalatest" %% "scalatest" % "3.2.18" % Test
val upickle = "com.lihaoyi" %% "upickle" % "4.0.2"

lazy val root = (project in file("."))
  .settings(
    name := "yavg",
    libraryDependencies ++= Seq(spinalCore, spinalLib, spinalIdslPlugin, scribe, scribeFile, scalacheck, scalatest, upickle)
  )

fork := true

ThisBuild / version := "0.1.0-SNAPSHOT"

ThisBuild / scalaVersion := "2.13.14"

val spinalVersion = "1.12.0"
val spinalCore = "com.github.spinalhdl" %% "spinalhdl-core" % spinalVersion
val spinalLib = "com.github.spinalhdl" %% "spinalhdl-lib" % spinalVersion
val spinalIdslPlugin = compilerPlugin("com.github.spinalhdl" %% "spinalhdl-idsl-plugin" % spinalVersion)
val scribe = "com.outr" %% "scribe" % "3.10.1"

lazy val root = (project in file("."))
  .settings(
    name := "yavg",
    libraryDependencies ++= Seq(spinalCore, spinalLib, spinalIdslPlugin, scribe)
  )

fork := true


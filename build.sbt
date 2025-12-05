scalaVersion := "2.13.10"

val chiselVersion = "3.6.0"

addCompilerPlugin(
  "edu.berkeley.cs" % "chisel3-plugin" % chiselVersion cross CrossVersion.full
)

libraryDependencies ++= Seq(
  "edu.berkeley.cs" %% "chisel3"    % chiselVersion,
  "edu.berkeley.cs" %% "chiseltest" % "0.6.0" % "test",
  "org.scalatest"   %% "scalatest"  % "3.2.14" % "test"
)

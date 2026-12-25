// kubuszok plugin (bundles: sbt-git, sbt-scalafmt, sbt-scoverage, sbt-projectmatrix, sbt-commandmatrix, sbt-pgp, sbt-mima-plugin, sbt-ide-settings, sbt-welcome, sbt-scalajs, sbt-scala-native)
addSbtPlugin("com.kubuszok" % "sbt-kubuszok" % "0.2.7")
// benchmarks
addSbtPlugin("com.github.sbt" % "sbt-jmh" % "0.4.9")

ThisBuild / libraryDependencySchemes += "org.scala-lang.modules" %% "scala-xml" % VersionScheme.Always

// A Scala Native library makes every build using it use at least the Scala Native version it was built with, so the
// Native artifacts are built with the oldest one that works: 0.5.12 is the first with the standard library of Scala 3.3.9.
dependencyOverrides += Defaults.sbtPluginExtra(
  "org.scala-native" % "sbt-scala-native" % "0.5.12",
  (pluginCrossBuild / sbtBinaryVersion).value,
  (update / scalaBinaryVersion).value
)

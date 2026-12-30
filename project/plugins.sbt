// kubuszok plugin (bundles: sbt-git, sbt-scalafmt, sbt-scoverage, sbt-projectmatrix, sbt-commandmatrix, sbt-pgp, sbt-mima-plugin, sbt-ide-settings, sbt-welcome, sbt-scalajs, sbt-scala-native)
addSbtPlugin("com.kubuszok" % "sbt-kubuszok" % "0.2.7")
// benchmarks
addSbtPlugin("com.github.sbt" % "sbt-jmh" % "0.4.9")

ThisBuild / libraryDependencySchemes += "org.scala-lang.modules" %% "scala-xml" % VersionScheme.Always

// Ahead of sbt-kubuszok: the Native artifacts are built with the newest Scala Native, so that its regressions show up
// here while it works towards 1.0 (it also raises the minimum Scala Native of the builds using Hearth to this version).
dependencyOverrides += Defaults.sbtPluginExtra(
  "org.scala-native" % "sbt-scala-native" % "0.5.14",
  (pluginCrossBuild / sbtBinaryVersion).value,
  (update / scalaBinaryVersion).value
)
// fat JAR of the application that ships only hearth-runtime (hearth-runtime-only-tests)
addSbtPlugin("com.eed3si9n" % "sbt-assembly" % "2.3.1")

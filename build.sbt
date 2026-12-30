import sbtwelcome.UsefulTask
import commandmatrix.extra.*
import kubuszok.sbt._
import kubuszok.sbt.KubuszokPlugin.autoImport._
import com.typesafe.tools.mima.core._
import com.typesafe.tools.mima.core.ProblemFilters._
import PipeOps._
import RuntimeOnlyAppCheck.checkRuntimeOnlyApp

// Versions:

val versions = new {
  // Versions we are publishing for.
  val scala213 = "2.13.16"
  val scala3 = "3.3.9"

  // Regression test versions (always-visible tier rows, not env-var-controlled).
  val scala213NextLts = "2.13.18"
  val scala3NextLts = "3.9.0"
  val scala3Next = "3.10.2-RC2"

  // Which versions should be cross-compiled for publishing.
  val scalas = List(scala213, scala3)
  val platforms = List(VirtualAxis.jvm, VirtualAxis.js, VirtualAxis.native)

  // Dependencies.
  val kindProjector = "0.13.4"
  val munit = "1.3.7"
  val scalacheck = "1.20.0"
  val scalaXml = "2.5.0"
}

// Scala 3 is the default axis (no suffix in project IDs). Scala 2.13 gets the "2" suffix.
val scala3DefaultAxes: Seq[VirtualAxis] = Seq(VirtualAxis.jvm, VirtualAxis.scalaABIVersion("3.0.0"))

// Scala 2 axis with short "2" suffix (someVariations would produce "2_13" from the binary version).
val scala2Axis: VirtualAxis.ScalaVersionAxis = VirtualAxis.scalaVersionAxis(versions.scala213, "2")

// Tier axes for regression testing. Test modules declare these alongside the LTS scalaVersion axis,
// then override scalaVersion to the regression version in their row's configure callback.
val tierNextLts = ScalaTierAxis("NextLts", "next-lts")
val tierNext = ScalaTierAxis("Next", "next")
// Scala 3 cross-quotes rewrite by symbol after the typer by default; these rows keep testing the old syntactic
// rewriting (`-P:hearth.cross-quotes:typed=false`), which users can still opt into.
val tierUntypedCq = ScalaTierAxis("UntypedCq", "untyped-cq")
val tierUntypedCqNextLts = ScalaTierAxis("UntypedCqNextLts", "untyped-cq-next-lts")

// Version-range helpers for scalacOptions.
def scala3Minor(sv: String): Option[Int] =
  if (sv.startsWith("3.")) Some(sv.stripPrefix("3.").takeWhile(_.isDigit).toInt) else None
def isScala3RequiresJdk17(sv: String): Boolean = scala3Minor(sv).exists(_ >= 8)
def isScala3PostLts(sv: String): Boolean = scala3Minor(sv).exists(_ >= 5)

// Development settings:

val dev = new DevProperties(
  scala213 = Some(versions.scala213),
  scala3 = Some(versions.scala3),
  platforms = versions.platforms
)

val only1VersionInIDE = dev.only1VersionInIDE :+ MatrixAction
  .ForPlatform(VirtualAxis.jvm)
  .Configure(
    _.settings(
      // There is a bug in Scala Native 0.5.14 which crashes when seeing this flag, so we disable it for non-JVM.
      scalacOptions ++= { if (scalaVersion.value == versions.scala3) Seq("-Yfuture-lazy-vals") else Seq.empty }
    )
  )

// IDE skip predicate for Scala 2 rows.
val scala2IdeSkip: String => Boolean = {
  val ideScala = dev.prop("ide.scala").getOrElse("3")
  val idePlatform = dev.prop("ide.platform").getOrElse("jvm")
  platform => ideScala != "2.13" || idePlatform != platform
}

val logCrossQuotes =
  dev.prop("log.cross-quotes") match {
    case Some("true")    => true
    case Some("false")   => false
    case Some(otherwise) => otherwise
    case None            => !isCI
  }

// Common settings:

// Allow munit's Scala 2.13.18 dependency when we compile with 2.13.16 (backwards compatible per SIP-51)
// and Scala.js 1.21.0 dependency (it requires 2.13.17)
Global / allowUnsafeScalaLibUpgrade := true

// The hearth-cross-quotes on Scala 3 are plugins (JVM-only). Scala 2 cross-quotes are macros
// (all platforms) — wired manually in each module's scala2Rows configure callback.
val defineCrossQuotes = List(
  MatrixAction {
    case (version, List(VirtualAxis.js))     => version.isScala3
    case (version, List(VirtualAxis.native)) => version.isScala3
    case _                                   => false
  }.Skip
)

// Cross-quotes Scala 3 compiler plugin wiring (someVariations only handles Scala 3 now).
val useCrossQuotes = List(
  MatrixAction
    .ForScala(_.isScala3)
    .Configure(
      _.settings(
        scalacOptions ++= {
          val jar = (hearthCrossQuotes.jvm(versions.scala3) / Compile / packageBin).value
          Seq(
            s"-Xplugin:${jar.getAbsolutePath}",
            s"-Jdummy=${jar.lastModified}",
            s"-P:hearth.cross-quotes:logging=$logCrossQuotes"
          )
        }
      )
    )
)

// Scala 2 cross-quotes wiring per platform (passed to scala2Rows configure callbacks).
def scala2CqJvm(p: Project): Project =
  p.dependsOn(hearthCrossQuotes.jvm(versions.scala213))
    .settings(scalacOptions += s"-Xmacro-settings:hearth.cross-quotes.logging=$logCrossQuotes")
def scala2CqJs(p: Project): Project =
  p.dependsOn(hearthCrossQuotes.js(versions.scala213))
    .settings(scalacOptions += s"-Xmacro-settings:hearth.cross-quotes.logging=$logCrossQuotes")
def scala2CqNative(p: Project): Project =
  p.dependsOn(hearthCrossQuotes.native(versions.scala213))
    .settings(scalacOptions += s"-Xmacro-settings:hearth.cross-quotes.logging=$logCrossQuotes")

val settings = Seq(
  scalacOptions ++= {
    val sv = scalaVersion.value
    foldVersion(sv)(
      for3 = Seq(
        // format: off
        "-encoding", "UTF-8",
        "-release", if (isScala3RequiresJdk17(sv)) "17" else "11",
        // format: on
      ) ++ (if (sv == versions.scala3) Seq("-rewrite", "-source", "3.3-migration")
            else Seq()) ++ Seq(
        "-unchecked",
        "-deprecation",
        "-explain",
        "-explain-cyclic",
        "-explain-types",
        "-feature",
        "-no-indent",
        "-Wconf:msg=Unreachable case:s",
        "-Wconf:msg=Missing symbol position:s",
        "-Wconf:msg=should be provided with a .using. clause:s",
        "-Wconf:msg=with as a type operator has been deprecated:s",
        "-Wnonunit-statement",
        "-Wunused:privates",
        "-Wunused:locals",
        "-Wunused:explicits",
        "-Wunused:implicits",
        "-Wunused:params",
        "-Wvalue-discard",
        "-Werror",
        "-Xcheck-macros"
      ) ++ (if (isScala3PostLts(sv)) Seq("-Xkind-projector:underscores")
            else Seq("-Ykind-projector:underscores")),
      for2_13 = Seq(
        // format: off
        "-encoding", "UTF-8",
        "-release", "11",
        // format: on
        "-unchecked",
        "-deprecation",
        "-explaintypes",
        "-feature",
        "-language:higherKinds",
        "-Wconf:cat=scala3-migration:s",
        "-Wconf:cat=deprecation&origin=hearth.*:s",
        "-Wconf:msg=The outer reference in this type test cannot be checked at run time:s",
        "-Wconf:msg=discarding unmoored doc comment:s",
        "-Wconf:msg=Could not find any member to link for:s",
        "-Wconf:msg=Variable .+ undefined in comment for:s",
        "-Wunused:patvars",
        "-Xfatal-warnings",
        "-Xlint:adapted-args",
        "-Xlint:delayedinit-select",
        "-Xlint:doc-detached",
        "-Xlint:inaccessible",
        "-Xlint:infer-any",
        "-Xlint:nullary-unit",
        "-Xlint:option-implicit",
        "-Xlint:package-object-classes",
        "-Xlint:poly-implicit-overload",
        "-Xlint:private-shadow",
        "-Xlint:stars-align",
        "-Xlint:type-parameter-shadow",
        "-Xsource:3",
        "-Yrangepos",
        "-Ywarn-dead-code",
        "-Ywarn-numeric-widen",
        "-Ywarn-unused:locals",
        "-Ywarn-unused:imports",
        "-Ywarn-macros:after",
        "-Ytasty-reader"
      ) ++
        (if (sv == versions.scala213NextLts)
           Seq(
             "-Wconf:msg=a type was inferred to be kind-polymorphic `Nothing` to conform to:s",
             "-Xsource-features:eta-expand-always"
           )
         else Seq.empty)
    )
  }
)

val jvmOnlySettings = Seq(
  scalacOptions ++= { if (scalaVersion.value == versions.scala3) Seq("-Yfuture-lazy-vals") else Seq.empty }
)

// Source directory settings for each test tier. LTS rows include scala-lts* dirs (shared with Next-LTS).
// Next-LTS rows additionally include scala-next-lts* dirs. Next rows include scala-next* dirs only.
// All of them include scala-typed-cq* dirs, which only the untyped cross-quotes rows leave out.
def tierSourceDirs(tiers: String*): Seq[Setting[?]] = {
  def resolveDirs(srcDir: java.nio.file.Path, scope: String, sv: String): Seq[File] =
    tiers.flatMap { tier =>
      Seq(srcDir.resolve(s"$scope/scala-$tier").toFile) ++
        foldVersion(sv)(
          for3 = Seq(srcDir.resolve(s"$scope/scala-$tier-3").toFile),
          for2_13 = Seq(srcDir.resolve(s"$scope/scala-$tier-2").toFile)
        )
    }
  // The tier rows inherit the settings of the project's LTS row, so its tier directories have to be dropped before
  // a row adds its own - appending alone would compile `scala-lts*` sources on the Next tier too.
  val tierDir = "scala-(lts|next-lts|next|typed-cq)(-2|-3)?".r
  def withoutTierDirs(dirs: Seq[File]): Seq[File] = dirs.filterNot(dir => tierDir.pattern.matcher(dir.getName).matches)
  Seq(
    Compile / unmanagedSourceDirectories := withoutTierDirs((Compile / unmanagedSourceDirectories).value) ++
      resolveDirs(sourceDirectory.value.toPath, "main", scalaVersion.value),
    Test / unmanagedSourceDirectories := withoutTierDirs((Test / unmanagedSourceDirectories).value) ++
      resolveDirs(sourceDirectory.value.toPath, "test", scalaVersion.value)
  )
}

// Tests that only the default, typed Scala 3 cross-quotes can pass live in scala-typed-cq-3/: every row compiles them
// except the untyped ones.
val ltsSourceDirs: Seq[Setting[?]] = tierSourceDirs("lts", "typed-cq")
val nextLtsSourceDirs: Seq[Setting[?]] = tierSourceDirs("lts", "next-lts", "typed-cq")
val nextSourceDirs: Seq[Setting[?]] = tierSourceDirs("next", "typed-cq")
val untypedCqSourceDirs: Seq[Setting[?]] = tierSourceDirs("lts")
val untypedCqNextLtsSourceDirs: Seq[Setting[?]] = tierSourceDirs("lts", "next-lts")
// Custom rows do not get the platform directories, but the untyped rows should run every test the LTS JVM row runs.
val untypedCqJvmSourceDirs: Seq[Setting[?]] = Seq(
  Test / unmanagedSourceDirectories += sourceDirectory.value / "test" / "scalajvm"
)

// Scala 3 cross-quotes plugin options for the tier rows (which do not get `useCrossQuotes`).
def crossQuotesPluginOptions(typed: Boolean): Def.Initialize[Task[Seq[String]]] = Def.task {
  val jar = (hearthCrossQuotes.jvm(versions.scala3) / Compile / packageBin).value
  Seq(
    s"-Xplugin:${jar.getAbsolutePath}",
    s"-Jdummy=${jar.lastModified}",
    s"-P:hearth.cross-quotes:logging=$logCrossQuotes"
  ) ++ (if (typed) Seq.empty else Seq("-P:hearth.cross-quotes:typed=false"))
}

val dependencies = Seq(
  libraryDependencies ++= Seq(
    "org.scalameta" %%% "munit" % versions.munit % Test,
    "org.scalacheck" %%% "scalacheck" % versions.scalacheck % Test
  ),
  libraryDependencies ++= foldVersion(scalaVersion.value)(
    for3 = Seq.empty,
    for2_13 = Seq(
      "org.scala-lang" % "scala-reflect" % scalaVersion.value % Provided,
      // some macro internals (e.g. `scala.reflect.macros.contexts.Context`) live in scala-compiler; Hearth needs it
      // only to compile its own macros, which run inside the compiler - `Provided` keeps it off downstream classpaths
      "org.scala-lang" % "scala-compiler" % scalaVersion.value % Provided,
      compilerPlugin("org.typelevel" % "kind-projector" % versions.kindProjector cross CrossVersion.full)
    )
  )
)

val publishSettings = Seq(
  organization := "com.kubuszok",
  homepage := Some(url("https://scala-hearth.readthedocs.io")),
  organizationHomepage := Some(url("https://kubuszok.com")),
  licenses := Seq("Apache-2.0" -> url("https://www.apache.org/licenses/LICENSE-2.0")),
  scmInfo := Some(
    ScmInfo(
      url("https://github.com/kubuszok/hearth/"),
      "scm:git:git@github.com:kubuszok/hearth.git"
    )
  ),
  startYear := Some(2025),
  developers := List(
    Developer("MateuszKubuszok", "Mateusz Kubuszok", "", url("https://kubuszok.com"))
  ),
  pomExtra := (
    <issueManagement>
      <system>GitHub issues</system>
      <url>https://github.com/kubuszok/hearth/issues</url>
    </issueManagement>
  ),
  projectType := ProjectType.ScalaLibrary
)

// The last released version we check binary compatibility against. Bump this on every release.
val mimaPreviousVersion = "0.4.7"

// hearth-runtime and hearth-compiletime were split out of hearth after 0.4.x, so until they have releases of their own
// each is compared with the last release of hearth, limited to the classes it took over.
val hearthRuntimePackages = List("hearth.source.", "hearth.typename.", "hearth.data.", "hearth.runtime.")
val hearthRuntimeRootClasses = List(
  "HearthVersion",
  "LibraryJar",
  "JDKVersion",
  "JDKVersionsCompanionCompat",
  "ScalaVersion",
  "ScalaVersionsCompanionCompat",
  "LanguageVersion",
  "LanguageVersionCompanionCompat",
  "Platform",
  "PlatformCompanionCompat"
).map("hearth." + _)
def isInHearthRuntime(problem: Problem): Boolean = problem.matchName.exists { name =>
  hearthRuntimePackages.exists(name.startsWith) || hearthRuntimeRootClasses.exists { cls =>
    name == cls || List(".", "$", "#").exists(separator => name.startsWith(cls + separator))
  }
}

val mimaSettings = Seq(
  mimaPreviousArtifacts := {
    val previousVersions = moduleName.value match {
      case "hearth-better-printers" | "hearth-cross-quotes" | "hearth-micro-fp" | "hearth-runtime" |
          "hearth-compiletime" | "hearth-munit" =>
        Set(mimaPreviousVersion)
      // No code of its own since the split: its binary compatibility is that of hearth-runtime and hearth-compiletime.
      case "hearth" => Set()
      case "hearth-build" | "hearth-tests" | "hearth-tests-without-scala-reflect" | "hearth-tests-unused-nowarn" |
          "hearth-sandwich-examples-213" | "hearth-sandwich-examples-3" | "hearth-sandwich-tests" |
          "hearth-runtime-only-tests" | "debug-hearth-better-printers" | "debug-hearth" =>
        Set()
      case name => sys.error(s"All modules should be explicitly checked or ignored for MiMa, missing: $name")
    }
    val previousModuleName = moduleName.value match {
      case "hearth-runtime" | "hearth-compiletime" => "hearth"
      case name                                    => name
    }
    // `.cross(crossVersion.value)` applies the project's own, platform-aware cross-version (CrossVersion.binary on
    // JVM, ScalaJSCrossVersion.binary on JS, ScalaNativeCrossVersion.binary on Native) so that MiMa compares each
    // artifact against the matching previous one (`hearth_sjs1_2.13`, `hearth_native0.5_2.13`, ...) instead of always
    // resolving the JVM artifact (`hearth_2.13`) - which would report all JVM-only classes as "missing".
    previousVersions.map(v => (organization.value % previousModuleName % v).cross(crossVersion.value))
  },
  mimaFailOnNoPrevious := {
    moduleName.value match {
      case "hearth-better-printers" | "hearth-cross-quotes" | "hearth-micro-fp" | "hearth-runtime" |
          "hearth-compiletime" | "hearth-munit" =>
        true
      case "hearth" | "hearth-build" | "hearth-tests" | "hearth-tests-without-scala-reflect" |
          "hearth-tests-unused-nowarn" | "hearth-sandwich-examples-213" | "hearth-sandwich-examples-3" |
          "hearth-sandwich-tests" | "hearth-runtime-only-tests" | "debug-hearth-better-printers" | "debug-hearth" =>
        false
      case name => sys.error(s"All modules should be explicitly checked or ignored for MiMa, missing: $name")
    }
  },
  mimaBinaryIssueFilters ++= {
    moduleName.value match {
      case "hearth-runtime"     => Seq((problem: Problem) => isInHearthRuntime(problem))
      case "hearth-compiletime" => Seq((problem: Problem) => !isInHearthRuntime(problem))
      case _                    => Seq.empty
    }
  },
  // Binary-compatibility exceptions.
  //
  // Hearth's public surface is a set of traits (MacroCommons and the traits it mixes in) that ONLY we implement and
  // that USERS mix into their own macro bundles. For such mix-ins the rule that matters is:
  //
  //   * A NEW TOP-LEVEL member (val/var/object, or an abstract def) added to a mixed-in trait IS breaking: during
  //     linearization the user's bundle must now provide/forward it, so a bundle compiled against the old version
  //     fails to link against the new one. MiMa flags these as ReversedMissingMethodProblem / (Inherited)
  //     NewAbstractMethodProblem - keep them.
  //   * A member added inside a NESTED scope (a method/val/object on a nested class or object, e.g. a method on
  //     `Classes#CaseClass`) is NOT observable by users: the only code that instantiates or mixes in those nested
  //     definitions is Hearth's own, which is evicted together with the interface. A user upgrading gets both the
  //     new interface and its new implementation atomically, so the change can never be witnessed as a link error.
  //     (MiMa does not even report adding a method to a nested *class* - only trait members turn into forwarders.)
  //
  // Only the second kind may be excluded here, and each exclusion must cite why it is not user-observable.
  //
  // Example of an allowed exclusion (a member added to a NESTED trait/object that MiMa would otherwise flag):
  //   exclude[ReversedMissingMethodProblem]("hearth.typed.SomeTrait#SomeNestedTrait.newHelper")
  mimaBinaryIssueFilters ++= Seq(
    // `DstrValueStep` (one value-argument clause of a call being destructured) gained the type of the applied function.
    // It is a `private` case class nested in the Scala 2 `ExprsScala2` cake trait, built and matched only inside it, so
    // no user code can reference it; its bytecode is public only because Scala 2 emits private members that way.
    exclude[DirectMissingMethodProblem]("hearth.typed.ExprsScala2#DstrValueStep.copy"),
    exclude[DirectMissingMethodProblem]("hearth.typed.ExprsScala2#DstrValueStep.this"),
    exclude[MissingTypesProblem]("hearth.typed.ExprsScala2$DstrValueStep$"),
    exclude[DirectMissingMethodProblem]("hearth.typed.ExprsScala2#DstrValueStep.apply"),
    // NOTE: never filter a signature change of a method that provider extensions call (e.g. `skipped(String)`):
    // extensions are pre-compiled, ServiceLoader-loaded binaries - they are NOT recompiled against the Hearth that
    // loads them, so such a change throws NoSuchMethodError at link time.
    // `lastMatchProvenance` provider-provenance state added to the NESTED trait `StdExtensions#ProvidedCompanion`.
    // That trait is part of the MacroCommons cake and is implemented ONLY by Hearth's own std companion objects
    // (IsCollection/IsOption/IsEither/IsValueType/CtorLikes), which live in the same trait - so the interface and its
    // implementations are always evicted together and no user has a standalone implementation to break. The public
    // accessor is a `final def`; these two are just the synthetic getter/setter of its `private var` backing field.
    exclude[ReversedMissingMethodProblem](
      "hearth.std.StdExtensions#ProvidedCompanion.hearth$std$StdExtensions$ProvidedCompanion$$lastMatchProvenanceValue"
    ),
    exclude[ReversedMissingMethodProblem](
      "hearth.std.StdExtensions#ProvidedCompanion.hearth$std$StdExtensions$ProvidedCompanion$$lastMatchProvenanceValue_="
    ),
    // `annotated` added to the NESTED trait `Exprs#ExprModule`. That trait is part of the MacroCommons cake and
    // is implemented ONLY by Hearth's own `Expr` object (in ExprsScala2/ExprsScala3), so the interface and its
    // implementation are always evicted together - no user has a standalone `ExprModule` implementation to break.
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#ExprModule.annotated"),
    // `asImplicit`, `ofImplicitDef` and the `private[typed]` hooks behind `ImplicitDefBuilder` added to the NESTED trait
    // `Exprs#ValDefBuilderModule`. That trait is part of the MacroCommons cake and is implemented ONLY by Hearth's own
    // `ValDefBuilder` object (in ExprsScala2/ExprsScala3), so the interface and its implementation are always evicted
    // together.
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#ValDefBuilderModule.asImplicit"),
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#ValDefBuilderModule.ofImplicitDef"),
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#ValDefBuilderModule.buildImplicitDef"),
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#ValDefBuilderModule.buildCachedImplicitDef"),
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#ValDefBuilderModule.forwardDeclareImplicitDef"),
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#ValDefBuilderModule.isImplicitDefDeclared"),
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#ValDefBuilderModule.isImplicitDefBuilt"),
    // The accessor of the NEW nested `object TypeParameterDefinition` inside the NESTED trait `Exprs#ValDefsModule`
    // (a trait-nested-module artifact), implemented ONLY by Hearth's own `ValDefs` object (in ExprsScala2/ExprsScala3),
    // so the interface and its implementation are always evicted together.
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#ValDefsModule.TypeParameterDefinition"),
    // `destructuredReferences` - the platform hook behind
    // `DestructuredExpr.findReferences` - added to the NESTED trait `Exprs#ExprModule`, `private[hearth]` and
    // implemented ONLY by Hearth's own `Expr` object (in ExprsScala2/ExprsScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#ExprModule.destructuredReferences"),
    // `destructuredCalls` - the platform hook behind `DestructuredExpr.findCalls` - added to the NESTED trait
    // `Exprs#ExprModule`, `private[hearth]` and implemented ONLY by Hearth's own `Expr` object (in ExprsScala2/
    // ExprsScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#ExprModule.destructuredCalls"),
    // `asSeqExpr` added to the NESTED trait `Exprs#VarArgsModule`, implemented ONLY by Hearth's own `VarArgs` object
    // (in ExprsScala2/ExprsScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#VarArgsModule.asSeqExpr"),
    // `enclosingMethodParameters` added to the NESTED trait `Environments#EnvironmentModule`. That trait is part of the
    // MacroCommons cake and is implemented ONLY by Hearth's own `Environment` object (in EnvironmentsScala2/
    // EnvironmentsScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.Environments#EnvironmentModule.enclosingMethodParameters"),
    // `uninferredMembersOf` - the platform hook behind `Enclosure.Class/Object.uninferredMembers` - added to the NESTED
    // trait `Environments#EnvironmentModule`, `private[hearth]` and implemented ONLY by Hearth's own `Environment` object
    // (in EnvironmentsScala2/EnvironmentsScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.Environments#EnvironmentModule.uninferredMembersOf"),
    // `enclosingMacroExpansions` added to the NESTED trait `Environments#EnvironmentModule`, implemented ONLY by Hearth's
    // own `Environment` object (in EnvironmentsScala2/EnvironmentsScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.Environments#EnvironmentModule.enclosingMacroExpansions"),
    // `currentExpansionOwner` and `isExpandedInside` added to the NESTED trait `Environments#EnvironmentModule`,
    // implemented ONLY by Hearth's own `Environment` objects (in EnvironmentsScala2/EnvironmentsScala3), same reasoning
    // as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.Environments#EnvironmentModule.currentExpansionOwner"),
    exclude[ReversedMissingMethodProblem]("hearth.Environments#EnvironmentModule.isExpandedInside"),
    // `byNameUnderlying` - the platform hook behind `Parameter.byNameUnderlying` - added to the NESTED trait
    // `UntypedTypes#UntypedTypeModule`, `private[hearth]` and implemented ONLY by Hearth's own `UntypedType` object (in
    // UntypedTypesScala2/UntypedTypesScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.byNameUnderlying"),
    // `functionComponents` (the platform hook behind `isFunction`/`Type.functionComponents`) added to the NESTED trait
    // `UntypedTypes#UntypedTypeModule`, implemented ONLY by Hearth's own `UntypedType` object (in UntypedTypesScala2/
    // UntypedTypesScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.functionComponents"),
    // `pseudoCompanionObject` added to the NESTED trait `UntypedTypes#UntypedTypeModule`, implemented ONLY by Hearth's
    // own `UntypedType` object (in UntypedTypesScala2/UntypedTypesScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.pseudoCompanionObject"),
    // `genericTupleElements` - the platform hook behind `CaseClass` of Scala 3 generic tuples - added to the NESTED trait
    // `UntypedTypes#UntypedTypeModule`, `private[hearth]` and implemented ONLY by Hearth's own `UntypedType` object (in
    // UntypedTypesScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.genericTupleElements"),
    // `mentionsTypeParamOfWildcard` - the platform hook behind calling members of `Box[?]` in `Method.Result.build` -
    // added to the NESTED trait `UntypedTypes#UntypedTypeModule`, `private[hearth]` and implemented ONLY by Hearth's own
    // `UntypedType` object (in UntypedTypesScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.mentionsTypeParamOfWildcard"),
    // `lambdaOver` added to the NESTED trait `UntypedTypes#UntypedTypeModule`, implemented ONLY by Hearth's own
    // `UntypedType` object (in UntypedTypesScala2/UntypedTypesScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.lambdaOver"),
    // `unionOf` - the platform hook behind `Enum.Matched.Group.valueAsUnion` - added to the NESTED trait
    // `UntypedTypes#UntypedTypeModule`, `private[hearth]` and implemented ONLY by Hearth's own `UntypedType` object (in
    // UntypedTypesScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.unionOf"),
    // `intersectionMembers`, `intersectionOf`, `typeMember` and `symbolFullName` added to the NESTED trait
    // `UntypedTypes#UntypedTypeModule`, implemented ONLY by Hearth's own `UntypedType` object (in
    // UntypedTypesScala2/UntypedTypesScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.intersectionMembers"),
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.intersectionOf"),
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.typeMember"),
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.symbolFullName"),
    // `anyOf` added to the NESTED trait `Exprs#MatchCaseModule`, implemented ONLY by Hearth's own `MatchCase` object (in
    // ExprsScala2/ExprsScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#MatchCaseModule.anyOf"),
    // `toIterableOption` added to the NESTED trait `Exprs#VarArgsModule`, implemented ONLY by Hearth's own `VarArgs`
    // object (in ExprsScala2/ExprsScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#VarArgsModule.toIterableOption"),
    // The type parameters shared by `localTypeParam` added to the NESTED trait
    // `EnvironmentCrossQuotesSupport#CrossQuotesSupport`, implemented ONLY by Hearth's own `CrossQuotes` object (in
    // EnvironmentsScala2, its self-type is `CrossQuotes.type`), same reasoning as `annotated` above. These two are the
    // synthetic getter and setter of its `private var`.
    exclude[ReversedMissingMethodProblem](
      "hearth.EnvironmentCrossQuotesSupport#CrossQuotesSupport.hearth$EnvironmentCrossQuotesSupport$CrossQuotesSupport$$localTypeParams"
    ),
    exclude[ReversedMissingMethodProblem](
      "hearth.EnvironmentCrossQuotesSupport#CrossQuotesSupport.hearth$EnvironmentCrossQuotesSupport$CrossQuotesSupport$$localTypeParams_="
    ),
    // `localCtor1`/`localCtor2` added to the NESTED trait `TypesCompat#TypeCompat`, which was empty on Scala 2 and needed
    // no reference to its outer trait. It is implemented ONLY by Hearth's own `Type` object (in TypesScala2, its self-type
    // is `Type.type`), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem](
      "hearth.typed.TypesCompat#TypeCompat.hearth$typed$TypesCompat$TypeCompat$$$outer"
    ),
    // Perf: `ClassViewResult.Incompatible` changed from a `case class` to a plain class so its `reason` (an
    // expensive `Type.prettyPrint`, discarded by most callers) can be computed lazily. The former binary surface is
    // preserved as far as shims can reach: `apply(String)`, the primary constructor `this(String)`, and
    // `copy(String)` / `copy$default$1()` are all reintroduced as `private[ClassViewResult]` members, which Scala
    // emits as PUBLIC bytecode (so 0.4.0-compiled callers still link) while hiding them from new source (so new call
    // sites resolve to the lazy `apply(=> String)` and `reason` stays lazy). Those therefore need NO filter.
    //
    // What remains below is STRUCTURAL - a plain class simply cannot carry it, and no shim can restore it without
    // either undoing the laziness or making it a `case class` again:
    //   * `unapply` returns `Some` instead of `Option`, so `case Incompatible(reason)` stays irrefutable and sealed
    //     matches stay exhaustive (returning `Option` would emit non-exhaustiveness warnings in downstream `-Werror`
    //     builds - a worse regression than this filter). Return-type overloading cannot provide both.
    //   * the companion loses its `AbstractFunction1[String, Incompatible]` parent (restoring it would force a PUBLIC
    //     `apply(String)`, reintroducing the overload ambiguity the shim exists to avoid).
    //   * Scala 3 `Mirror.Sum` (+`ordinal`) on `ClassViewResult` and `Mirror.Product` (`_1`, `fromProduct`) on
    //     `Incompatible` - case-class/Mirror machinery a plain class does not generate.
    // `ClassViewResult` is an internal parsing-result type that ONLY Hearth constructs; no user builds one via the
    // synthesized `Function1`/`Mirror`, so none of the below is user-observable.
    exclude[MissingTypesProblem]("hearth.typed.Classes$ClassViewResult$Incompatible$"),
    exclude[IncompatibleResultTypeProblem]("hearth.typed.Classes#ClassViewResult#Incompatible.unapply"),
    exclude[MissingTypesProblem]("hearth.typed.Classes$ClassViewResult$"),
    exclude[DirectMissingMethodProblem]("hearth.typed.Classes#ClassViewResult.ordinal"),
    exclude[DirectMissingMethodProblem]("hearth.typed.Classes#ClassViewResult#Incompatible._1"),
    exclude[DirectMissingMethodProblem]("hearth.typed.Classes#ClassViewResult#Incompatible.fromProduct"),
    // Perf: `Type.Cache` (a type-keyed memo) added to the NESTED trait `Types#TypeModule`, which is part of the
    // MacroCommons cake and implemented ONLY by Hearth's own platform `Type` object (TypesScala2/TypesScala3), so
    // interface and implementation are always evicted together - no user has a standalone `TypeModule` to break.
    exclude[ReversedMissingMethodProblem]("hearth.typed.Types#TypeModule.Cache"),
    // `Type.Ctor` (the companion with the helpers for user-defined type constructors and `Type.Ctor.Of`) added to the
    // NESTED trait `TypeConstructors#Ctors`, a parent of `Types#TypeModule` that is implemented ONLY by Hearth's own
    // platform `Type` object (TypesScala2/TypesScala3) - same reasoning as `Types#TypeModule.Cache` above.
    exclude[ReversedMissingMethodProblem]("hearth.typed.TypeConstructors#Ctors.Ctor"),
    // Perf: `unsortedMethods` (methods without the expensive position-resolving `sortMethods` pass) added to the
    // NESTED trait `UntypedMethods#UntypedMethodModule`, part of the MacroCommons cake and implemented ONLY by
    // Hearth's own platform `UntypedMethod` object (UntypedMethodsScala2/Scala3) - interface and implementation are
    // always evicted together, so no user has a standalone implementation to break.
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedMethods#UntypedMethodModule.unsortedMethods"),
    // Perf: `cacheBucketKey` (cheap Type.Cache bucket discriminator - dealiased type symbol) added to the NESTED
    // trait `UntypedTypes#UntypedTypeModule`, part of the MacroCommons cake and implemented ONLY by Hearth's own
    // platform `UntypedType` objects (UntypedTypesScala2/Scala3) - interface and implementation are always evicted
    // together, so no user has a standalone implementation to break. `private[hearth]` besides.
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.cacheBucketKey"),
    // Type.Lazy support: `withMacroEntryContext`/`macroEntryContextKey` added to the NESTED trait
    // `Environments#CrossQuotesModule`, implemented ONLY by Hearth's own platform `CrossQuotes` objects
    // (EnvironmentsScala2/Scala3) - interface and implementations are always evicted together, so no user has a
    // standalone implementation to break. `private[hearth]` besides.
    exclude[ReversedMissingMethodProblem]("hearth.Environments#CrossQuotesModule.withMacroEntryContext"),
    exclude[ReversedMissingMethodProblem]("hearth.Environments#CrossQuotesModule.macroEntryContextKey"),
    // Type.Lazy: the accessor of the NEW nested `object Lazy` inside `Types#TypeModule` (a Scala-2 trait-nested-module
    // artifact). TypeModule is part of the MacroCommons cake and implemented ONLY by Hearth's own platform `Type`
    // objects - interface and implementations are always evicted together, so no user has a standalone implementation
    // to break.
    exclude[ReversedMissingMethodProblem]("hearth.typed.Types#TypeModule.Lazy"),
    // AnonymousInstance of refined types: the `unsafeNewSubtype` overload taking type member definitions and the
    // `private[hearth]` hooks `refinementParents`/`abstractTypeMembers` added to the NESTED trait
    // `UntypedTypes#UntypedTypeModule`, implemented ONLY by Hearth's own `UntypedType` object (in UntypedTypesScala2/
    // UntypedTypesScala3), same reasoning as `annotated` above. The old 5-argument `unsafeNewSubtype` is kept (now
    // delegating to the new overload), so callers compiled against the previous version still link.
    exclude[ReversedMissingMethodProblem](
      "hearth.untyped.UntypedTypes#UntypedTypeModule.unsafeNewSubtype(java.lang.Object,scala.collection.immutable.List,scala.Option,scala.collection.immutable.List,scala.collection.immutable.List,scala.collection.immutable.List)scala.util.Either"
    ),
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.refinementParents"),
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.abstractTypeMembers"),
    // ...and the accessors of the NEW nested objects `UntypedTypeMemberDefinition`/`UntypedAbstractTypeMember` inside
    // that trait (a Scala-2 trait-nested-module artifact), same reasoning as `Types#TypeModule.Lazy` above.
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.UntypedTypeMemberDefinition"),
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.UntypedAbstractTypeMember"),
    // `summonImplicitWith` added to the NESTED trait `Exprs#ExprModule`, implemented ONLY by Hearth's own `Expr` object
    // (in ExprsScala2/ExprsScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#ExprModule.summonImplicitWith"),
    // `annotationConstructorCall` - the platform hook behind `Annotations.parse` - added to the NESTED trait
    // `Exprs#ExprModule`, `private[hearth]` and implemented ONLY by Hearth's own `Expr` object (in
    // ExprsScala2/ExprsScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#ExprModule.annotationConstructorCall"),
    // `isProperType` added to the NESTED trait `UntypedTypes#UntypedTypeModule`, implemented ONLY by Hearth's own
    // `UntypedType` object (in UntypedTypesScala2/UntypedTypesScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.isProperType"),
    // `implicitMethods` and `unsortedMethodsNamed` added to the NESTED trait `UntypedMethods#UntypedMethodModule`,
    // implemented ONLY by Hearth's own `UntypedMethod` object (in UntypedMethodsScala2/UntypedMethodsScala3), same
    // reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedMethods#UntypedMethodModule.implicitMethods"),
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedMethods#UntypedMethodModule.unsortedMethodsNamed"),
    // `unsortedCaseFields` (the `private[hearth]` hook behind `CaseClass.caseFields`) added to the NESTED trait
    // `UntypedMethods#UntypedMethodModule`, implemented ONLY by Hearth's own `UntypedMethod` object (in
    // UntypedMethodsScala2/UntypedMethodsScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedMethods#UntypedMethodModule.unsortedCaseFields"),
    // Configured summoning: `summoning` and its platform hooks `summonFor`/`summonWithGivensFor` added to the NESTED
    // trait `Exprs#ExprModule`, implemented ONLY by Hearth's own `Expr` object (in ExprsScala2/ExprsScala3), same
    // reasoning as `annotated` above; plus the accessor of the NEW nested `object SummoningConfig` (a Scala-2
    // trait-nested-module artifact), same reasoning as `Types#TypeModule.Lazy` above.
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#ExprModule.summoning"),
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#ExprModule.summonFor"),
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#ExprModule.summonWithGivensFor"),
    exclude[ReversedMissingMethodProblem]("hearth.typed.Exprs#ExprModule.SummoningConfig"),
    // `prefixObject` added to the NESTED trait `UntypedTypes#UntypedTypeModule`, implemented ONLY by Hearth's own
    // `UntypedType` object (in UntypedTypesScala2/UntypedTypesScala3), same reasoning as `annotated` above.
    exclude[ReversedMissingMethodProblem]("hearth.untyped.UntypedTypes#UntypedTypeModule.prefixObject"),
    // `NamedLookup` no longer holds the whole untyped method listing. It is a `private` class of the NESTED object
    // `Methods#Method`, created and read only there, so no code outside of Hearth can call the removed members.
    exclude[DirectMissingMethodProblem]("hearth.typed.Methods#Method#NamedLookup.this"),
    exclude[DirectMissingMethodProblem]("hearth.typed.Methods#Method#NamedLookup.untyped")
  )
)

val noPublishSettings =
  Seq(projectType := ProjectType.NonPublished)

// Command generation

// We keep a custom alias object since hearth has non-standard CI logic (hearthCrossQuotes is JVM-only, etc.)
lazy val al = new Aliases(
  published =
    Seq(hearthBetterPrinters, hearthCrossQuotes, hearthMicroFp, hearthRuntime, hearthCompiletime, hearth, hearthMunit),
  testOnly = Seq(
    hearthTests,
    hearthSandwichTests,
    hearthTestsWithoutScalaReflect,
    hearthTestsUnusedNowarn,
    hearthRuntimeOnlyTests
  )
) {
  private def isTierRow(id: String): Boolean =
    id.contains("NextLts") || id.endsWith("Next")

  override protected def projectIds(
      matrices: Seq[sbt.internal.ProjectMatrix],
      platform: String,
      scalaBinary: String
  ): Vector[String] =
    super.projectIds(matrices, platform, scalaBinary).filterNot(isTierRow)

  override def ci(platform: String, scalaBinary: String): String = {
    val base = super.ci(platform, scalaBinary)
    val mimaIds = projectIds(published, platform, scalaBinary)
      .filterNot(_.startsWith("hearthCrossQuotes"))
    val mimaReport = mimaIds.map(id => s"$id/mimaReportBinaryIssues")
    if (mimaReport.nonEmpty) s"$base ; ${mimaReport.mkString(" ; ")}"
    else base
  }
}

// Modules

lazy val root = (project in file("."))
  .enablePlugins(KubuszokRootPlugin)
  .settings(noPublishSettings)
  .settings(mimaSettings)
  .aggregate(hearthBetterPrinters.projectRefs *)
  .aggregate(hearthCrossQuotes.projectRefs *)
  .aggregate(hearthMicroFp.projectRefs *)
  .aggregate(hearthMunit.projectRefs *)
  .aggregate(hearthRuntime.projectRefs *)
  .aggregate(hearthCompiletime.projectRefs *)
  .aggregate(hearth.projectRefs *)
  .aggregate(hearthTests.projectRefs *)
  .aggregate(hearthSandwichTests.projectRefs *)
  .aggregate(hearthTestsWithoutScalaReflect.projectRefs *)
  .aggregate(hearthTestsUnusedNowarn.projectRefs *)
  .aggregate(hearthRuntimeOnlyTests.projectRefs *)
  .settings(
    moduleName := "hearth-build",
    name := "hearth-build",
    description := "Build setup for Hearth modules",
    logo :=
      s"""Hearth ${(version).value} build for (${versions.scala213}, ${versions.scala3}) x (Scala JVM, Scala.js $scalaJSVersion, Scala Native $nativeVersion)
         | - Regression tiers: Next-LTS (${versions.scala213NextLts} / ${versions.scala3NextLts}), Next (${versions.scala3Next})
         |
         |This build uses sbt-projectmatrix with sbt-commandmatrix helper:
         | - Scala 3 is the default (no suffix in project names)
         | - Scala 2.13 adds the "2" suffix
         | - Scala.js adds the "JS" suffix, Scala Native adds "Native"
         |
         |Test source directory tiers (in hearth-tests):
         | - scala/, scala-2/, scala-3/                             — all versions (must compile everywhere)
         | - scala-lts/, scala-lts-2/, scala-lts-3/                 — LTS + Next-LTS only (2.13.16+, and 3.3+, not 3.10+ - test code that cross compile on 2.13, and 3.3-3.9)
         | - scala-next-lts/, scala-next-lts-2/, scala-next-lts-3/  — Next-LTS only (2.13.18+, and 3.9 - test code that would work only at later versios that lowest supported, but wasn't deprecated by 3.10)
         | - scala-next/, scala-next-3/                             — Next only (3.10+ - test code that works at 3.10+, and contains no features deprecated by 3.10 or later)
         |The goal is to publish for the lowest supported Scala versions, but make sure that the code works on all the following Scala versions, even if e.g. some of syntax would become deprecated by later versions.
         |
         |When working with IntelliJ or Scala Metals, edit dev.properties to control which Scala version you're currently working with.
         |
         |If you need to test library locally in a different project, use publish-local-for-tests or manually publishLocal:
         | - hearth-better-printers (obligatory)
         | - hearth-cross-quotes (obligatory)
         | - hearth-micro-fp (obligatory)
         | - hearth-runtime (obligatory)
         | - hearth-compiletime (obligatory)
         | - hearth (obligatory, no code - depends on hearth-runtime and hearth-compiletime)
         | - hearth-munit (optional)
         |for the right Scala version and platform (see projects task).
         |""".stripMargin,
    usefulTasks := al.usefulTasks(
      extra = Seq(
        UsefulTask(
          (al.publishLocal("JVM", "2.13") ++ al.publishLocal("JVM", "3") :+ "show hearth/version").mkString(" ; "),
          "Publishes all Scala 2.13 and Scala 3 JVM artifacts to test snippets in documentation"
        ).alias("publish-local-for-tests"),
        UsefulTask(
          "hearthTests/test ; hearthTests2/test ; hearthSandwichTests/test ; hearthSandwichTests2/test ; hearthTestsWithoutScalaReflect2/test ; hearthTestsUnusedNowarn2/test ; hearthRuntimeOnlyTests/test ; hearthRuntimeOnlyTests2/test",
          "Quickly run LTS JVM tests"
        ).alias("quick-test"),
        UsefulTask(
          "hearthTests/clean ; hearthTests2/clean ; hearthSandwichTests/clean ; hearthSandwichTests2/clean ; hearthTestsWithoutScalaReflect2/clean ; hearthTestsUnusedNowarn2/clean ; hearthRuntimeOnlyTests/clean ; hearthRuntimeOnlyTests2/clean",
          "Quickly clean LTS JVM tests (useful to force-recompile macros)"
        ).alias("quick-clean"),
        UsefulTask(
          "hearthTestsNextLts/test ; hearthTests2NextLts/test ; hearthSandwichTestsNextLts/test ; hearthTestsUnusedNowarn2NextLts/test",
          "Quickly run Next-LTS (regression) JVM tests"
        ).alias("quick-test-next-lts"),
        UsefulTask(
          "hearthTestsNextLts/clean ; hearthTests2NextLts/clean ; hearthSandwichTestsNextLts/clean ; hearthTestsUnusedNowarn2NextLts/clean",
          "Quickly clean Next-LTS JVM tests"
        ).alias("quick-clean-next-lts"),
        UsefulTask(
          "hearthTestsNext/test",
          "Quickly run Next (forward) JVM tests"
        ).alias("quick-test-next"),
        UsefulTask(
          "hearthTestsNext/clean",
          "Quickly clean Next JVM tests"
        ).alias("quick-clean-next"),
        UsefulTask(
          "hearthTestsUntypedCq/test",
          "Quickly run Scala 3 LTS JVM tests with the old, untyped cross-quotes (typed=false)"
        ).alias("quick-test-untyped-cq"),
        UsefulTask(
          "hearthTestsUntypedCq/clean",
          "Quickly clean Scala 3 LTS JVM tests with the old, untyped cross-quotes (typed=false)"
        ).alias("quick-clean-untyped-cq"),
        UsefulTask(
          "hearthTestsUntypedCqNextLts/test",
          "Quickly run Next-LTS (Scala 3.9) JVM tests with the old, untyped cross-quotes (typed=false)"
        ).alias("quick-test-untyped-cq-next-lts"),
        UsefulTask(
          "hearthTestsUntypedCqNextLts/clean",
          "Quickly clean Next-LTS (Scala 3.9) JVM tests with the old, untyped cross-quotes (typed=false)"
        ).alias("quick-clean-untyped-cq-next-lts")
      )
    )
  )

lazy val hearthBetterPrinters = projectMatrix
  .in(file("hearth-better-printers"))
  .defaultAxes(scala3DefaultAxes: _*)
  .someVariations(List(versions.scala3), versions.platforms)(only1VersionInIDE *)
  .pipe(Scala2Rows.allPlatforms(_, scala2Axis, scala2IdeSkip))
  .disablePlugins(WelcomePlugin)
  .settings(
    moduleName := "hearth-better-printers",
    name := "hearth-better-printers",
    description := "Better alternatiteves to Scala 2's showCode and showRaw, and Scala 3's Printer.TreeStructure",
    libraryDependencies ++= foldVersion(scalaVersion.value)(
      for3 = Seq(),
      // Only needed to compile this module (the printers run inside the compiler, which already has it);
      // `Provided` keeps the 12 MB compiler jar off the compile/runtime classpath of every downstream user.
      for2_13 = Seq("org.scala-lang" % "scala-compiler" % scalaVersion.value % Provided)
    )
  )
  .settings(settings *)
  .settings(publishSettings *)
  .settings(mimaSettings *)

lazy val hearthCrossQuotes = projectMatrix
  .in(file("hearth-cross-quotes"))
  .defaultAxes(scala3DefaultAxes: _*)
  .someVariations(List(versions.scala3), versions.platforms)((defineCrossQuotes ++ only1VersionInIDE) *)
  .pipe(Scala2Rows.allPlatforms(_, scala2Axis, scala2IdeSkip))
  .enablePlugins(SourceGenPlugin)
  .disablePlugins(WelcomePlugin, MimaPlugin)
  .settings(
    moduleName := "hearth-cross-quotes",
    name := "hearth-cross-quotes",
    description := "Utilities for hurting little kittens",
    libraryDependencies ++= foldVersion(scalaVersion.value)(
      for3 = Seq("org.scala-lang" %% "scala3-compiler" % scalaVersion.value),
      // Only needed to compile this module (the cross-quotes macros run inside the compiler, which already has
      // it); `Provided` keeps the compiler jar off the classpath of every downstream user.
      for2_13 = Seq("org.scala-lang" % "scala-compiler" % scalaVersion.value % Provided)
    ),
    SourceGenPlugin.autoImport.generateHearthSources := {
      val outDir = (Compile / sourceManaged).value
      val isScala3 = scalaVersion.value.startsWith("3.")
      if (isScala3) Seq.empty[File]
      else {
        val content = CrossQuotesMacrosGen.generate()
        val file = outDir / "hearth" / "cq" / "CrossQuotesMacrosCtorMethods.scala"
        ArityGen.writeIfChanged(file, content)
        Seq(file)
      }
    }
  )
  .settings(settings *)
  .settings(publishSettings *)
  .jvmPlatform(Seq(versions.scala3), jvmOnlySettings)
  .dependsOn(hearthBetterPrinters)

lazy val hearthMicroFp = projectMatrix
  .in(file("hearth-micro-fp"))
  .defaultAxes(scala3DefaultAxes: _*)
  .someVariations(List(versions.scala3), versions.platforms)(only1VersionInIDE *)
  .pipe(Scala2Rows.allPlatforms(_, scala2Axis, scala2IdeSkip))
  .disablePlugins(WelcomePlugin)
  .settings(
    moduleName := "hearth-micro-fp",
    name := "hearth-micro-fp",
    description := "Micro FP library, for using a few useful extension without fetching a whole FP library",
    scalacOptions ++= foldVersion(scalaVersion.value)(
      for3 = Seq.empty,
      for2_13 = Seq("-opt:l:inline") // we have a few @inline for micro-optimisations in micro-fp
    )
  )
  .settings(settings *)
  .settings(publishSettings *)
  .settings(dependencies *)
  .settings(mimaSettings *)
  .jvmPlatform(Seq(versions.scala3), jvmOnlySettings)

// What applications need at runtime: classes that macros generate code for (TypeName, Line, ...) or that users call
// (JDKVersion.runtimeJDKVersion, Data, ...). Their macros are implemented in hearth-compiletime, which depends on this
// module, so their companions only splice proxies that load the implementation with ServiceLoader.
lazy val hearthRuntime = projectMatrix
  .in(file("hearth-runtime"))
  .defaultAxes(scala3DefaultAxes: _*)
  .someVariations(List(versions.scala3), versions.platforms)(only1VersionInIDE *)
  .pipe(Scala2Rows.allPlatforms(_, scala2Axis, scala2IdeSkip))
  .disablePlugins(WelcomePlugin)
  .settings(
    moduleName := "hearth-runtime",
    name := "hearth-runtime",
    description := "The part of Hearth that code generated by macros, and applications, use at runtime"
  )
  .settings(settings *)
  .settings(publishSettings *)
  .settings(dependencies *)
  .settings(mimaSettings *)
  .jvmPlatform(Seq(versions.scala3), jvmOnlySettings)

// Everything that runs only during macro expansion.
lazy val hearthCompiletime = projectMatrix
  .in(file("hearth-compiletime"))
  .defaultAxes(scala3DefaultAxes: _*)
  .someVariations(List(versions.scala3), versions.platforms)(((only1VersionInIDE ++ useCrossQuotes)) *)
  .pipe(
    Scala2Rows.allPlatforms(
      _,
      scala2Axis,
      scala2IdeSkip,
      configJvm = scala2CqJvm,
      configJs = scala2CqJs,
      configNat = scala2CqNative
    )
  )
  .enablePlugins(SourceGenPlugin)
  .disablePlugins(WelcomePlugin)
  .settings(
    moduleName := "hearth-compiletime",
    name := "hearth-compiletime",
    description := "Utilities for writing cross-platform macro logic - the part used only during macro expansion",
    // Defining a macro annotation (`@MacroAdapters`) on Scala 2 needs the flag, just like expanding one.
    scalacOptions ++= foldVersion(scalaVersion.value)(for3 = Seq.empty, for2_13 = Seq("-Ymacro-annotations")),
    SourceGenPlugin.autoImport.generateHearthSources := {
      val outDir = (Compile / sourceManaged).value
      val isScala3 = scalaVersion.value.startsWith("3.")
      val content = if (isScala3) TypeConstructorsGen.scala3() else TypeConstructorsGen.scala2()
      val file = outDir / "hearth" / "typed" / "TypeConstructors.scala"
      ArityGen.writeIfChanged(file, content)
      Seq(file)
    }
  )
  .settings(settings *)
  .settings(publishSettings *)
  .settings(dependencies *)
  .settings(mimaSettings *)
  .settings(
    macroExtensionTraits := Seq(
      "hearth.std.StandardMacroExtension",
      // implementations of hearth-runtime's macros
      "hearth.internal.runtime.SourceMacrosFactory",
      "hearth.internal.runtime.TypeNameMacrosFactory",
      "hearth.internal.runtime.VersionsMacrosFactory"
    )
  )
  .jvmPlatform(Seq(versions.scala3), jvmOnlySettings)
  .dependsOn(hearthRuntime)
  .dependsOn(hearthMicroFp)
  .dependsOn(hearthBetterPrinters)

// The artifact that existing builds depend on: no code, only hearth-runtime and hearth-compiletime as dependencies.
lazy val hearth = projectMatrix
  .in(file("hearth"))
  .defaultAxes(scala3DefaultAxes: _*)
  .someVariations(List(versions.scala3), versions.platforms)(only1VersionInIDE *)
  .pipe(Scala2Rows.allPlatforms(_, scala2Axis, scala2IdeSkip))
  .disablePlugins(WelcomePlugin)
  .settings(
    moduleName := "hearth",
    name := "hearth",
    description := "Utilities for writing cross-platform macro logic (hearth-runtime and hearth-compiletime together)"
  )
  .settings(settings *)
  .settings(publishSettings *)
  .settings(mimaSettings *)
  .jvmPlatform(Seq(versions.scala3), jvmOnlySettings)
  .dependsOn(hearthRuntime)
  .dependsOn(hearthCompiletime)

lazy val hearthMunit = projectMatrix
  .in(file("hearth-munit"))
  .defaultAxes(scala3DefaultAxes: _*)
  .someVariations(List(versions.scala3), versions.platforms)(only1VersionInIDE *)
  .pipe(Scala2Rows.allPlatforms(_, scala2Axis, scala2IdeSkip))
  .disablePlugins(WelcomePlugin)
  .settings(
    moduleName := "hearth-munit",
    name := "hearth-munit",
    description := "MUnit testing utilities for Hearth-based tests",
    libraryDependencies ++= Seq(
      "org.scalameta" %%% "munit" % versions.munit,
      "org.scalacheck" %%% "scalacheck" % versions.scalacheck
    ),
    // Allow eviction of test-interface for Scala Native (munit requires 0.5.11, scalacheck requires 0.5.8)
    // Since test-interface 0.5.11 is backwards compatible with 0.5.8, we can safely use the newer version
    evictionErrorLevel := Level.Warn,
    // Allow munit's Scala 2.13.18 dependency when we compile with 2.13.16 (backwards compatible per SIP-51)
    allowUnsafeScalaLibUpgrade := true
  )
  .settings(settings *)
  .settings(publishSettings *)
  .settings(mimaSettings *)
  .jvmPlatform(Seq(versions.scala3), jvmOnlySettings)
  .dependsOn(hearth)

// Test normal use cases

lazy val hearthTests = projectMatrix
  .in(file("hearth-tests"))
  .defaultAxes(scala3DefaultAxes: _*)
  .someVariations(List(versions.scala3), versions.platforms)((only1VersionInIDE ++ useCrossQuotes) *)
  .pipe(
    Scala2Rows.allPlatforms(
      _,
      scala2Axis,
      scala2IdeSkip,
      configJvm = scala2CqJvm,
      configJs = scala2CqJs,
      configNat = scala2CqNative
    )
  )
  .enablePlugins(SourceGenPlugin)
  .disablePlugins(WelcomePlugin)
  .settings(
    moduleName := "hearth-tests",
    name := "hearth-tests",
    description := "Tests for hearth utilities",
    // MIO's timeout deadline and open scopes are global (one macro expansion at a time), and MioSpec sets them, so a
    // suite running MIO in parallel with it could time out on a deadline that is not its own.
    Test / parallelExecution := false,
    SourceGenPlugin.autoImport.generateHearthSources := {
      val outDir = (Compile / sourceManaged).value
      val isScala3 = scalaVersion.value.startsWith("3.")
      val implGen = outDir / "hearth" / "crossquotes" / "CrossCtorInjectionFixturesImplGen.scala"
      ArityGen.writeIfChanged(implGen, CrossCtorTestGen.generate())
      val bridge = outDir / "hearth" / "crossquotes" / "CrossCtorInjectionFixtures.scala"
      val bridgeContent =
        if (isScala3) CrossCtorTestGen.generateScala3Bridge()
        else CrossCtorTestGen.generateScala2Bridge()
      ArityGen.writeIfChanged(bridge, bridgeContent)
      val singletons = outDir / "hearth" / "crossquotes" / "CtorSingletons.scala"
      ArityGen.writeIfChanged(singletons, CrossCtorTestGen.generateSingletons())
      Seq(implGen, bridge, singletons)
    },
    // Tests of compilation errors that `compileErrors` cannot see (macro annotations, phases after the typer) run the
    // compiler in a separate JVM, with what it needs to compile code like this module's.
    Test / resourceGenerators += Def.task {
      val file = (Test / resourceManaged).value / "hearth-neg-compiler.properties"
      val isScala3 = scalaVersion.value.startsWith("3.")
      val keptOptions = (Compile / scalacOptions).value.filter { option =>
        option.startsWith("-Xplugin:") || option.startsWith("-P:") || option.startsWith("-Xsource") ||
        option.contains("kind-projector") || option.startsWith("-language:")
      }
      val properties = new java.util.Properties
      properties.setProperty("scala3", isScala3.toString)
      properties.setProperty("main", if (isScala3) "dotty.tools.dotc.Main" else "scala.tools.nsc.Main")
      properties.setProperty(
        "compilerClasspath",
        scalaInstance.value.allJars.map(_.getAbsolutePath).mkString(java.io.File.pathSeparator)
      )
      properties.setProperty(
        "classpath",
        (Compile / fullClasspath).value.map(_.data.getAbsolutePath).mkString(java.io.File.pathSeparator)
      )
      properties.setProperty("options", keptOptions.mkString("\n"))
      IO.createDirectory(file.getParentFile)
      val out = new java.io.FileOutputStream(file)
      try properties.store(out, null)
      finally out.close()
      Seq(file)
    }.taskValue,
    Test / sourceGenerators += Def.task {
      val outDir = (Test / sourceManaged).value
      val spec = outDir / "hearth" / "crossquotes" / "CrossCtorInjectionSpec.scala"
      ArityGen.writeIfChanged(spec, CrossCtorTestGen.generateSpec())
      Seq(spec)
    }.taskValue,
    libraryDependencies ++= foldVersion(scalaVersion.value)(
      for3 = Seq(),
      for2_13 = Seq("org.scala-lang.modules" %% "scala-xml" % versions.scalaXml)
    ),
    coverageExcludedFiles := ".*Fixtures;.*FixturesImpl;.*FixturesImplGen;.*/hearth/examples/.*",
    evictionErrorLevel := Level.Warn,
    // `@MacroAdapters` fixtures
    scalacOptions ++= foldVersion(scalaVersion.value)(for3 = Seq.empty, for2_13 = Seq("-Ymacro-annotations")),
    scalacOptions ++= Seq(
      "-Xmacro-settings:hearth.betterPrintersShouldFailOnUnsupportedTree=true",
      "-Xmacro-settings:hearth-tests.primitives.int=1024",
      "-Xmacro-settings:hearth-tests.primitives.long=65536L",
      "-Xmacro-settings:hearth-tests.primitives.float=3.14f",
      "-Xmacro-settings:hearth-tests.primitives.double=2.71828",
      "-Xmacro-settings:hearth-tests.primitives.boolean=true",
      "-Xmacro-settings:hearth-tests.primitives.explicit-string=\"hello\"",
      "-Xmacro-settings:hearth-tests.primitives.implicit-string=hello",
      // Another library's malformed setting (2 values of one key), which must not affect the settings of the others.
      "-Xmacro-settings:hearth-tests-malformed.value=1",
      "-Xmacro-settings:hearth-tests-malformed.value=2",
      "-Xmacro-settings:hearth.mioBenchmarkScopes=true",
      s"-Xmacro-settings:hearth.mioBenchmarkFlameGraphDir=${crossTarget.value / "flame-graphs"}"
    )
  )
  .settings(settings *)
  .settings(ltsSourceDirs *)
  .settings(publishSettings *)
  .settings(noPublishSettings *)
  .settings(dependencies *)
  .settings(mimaSettings *)
  .settings(
    macroExtensionTraits := Seq(
      "hearth.SuccessfulMacroExtension",
      "hearth.PartiallyFailedMacroExtension",
      "hearth.TotallyFailedMacroExtension"
    ),
    // Scala 2 checks unused parameters in macro expansions, where the parameters generated by Hearth (LambdaBuilder,
    // ValDefBuilder; named `...$macro$N`) must never be reported. The parameters written in the tests are silenced,
    // because Scala 2 also reports those that are passed to a macro, which does not put them into its expansion.
    Test / scalacOptions ++= (
      if (scalaVersion.value.startsWith("2."))
        Seq("-Wunused:params", "-Wconf:cat=unused-params:s", "-Wconf:cat=unused-params&msg=[$]macro[$]:e")
      else Seq.empty
    ),
    // The library silences this warning, which users get in their macros when they type-test a `final` class nested
    // in the cake (`case call: DestructuredExpr.MethodCall`), so the fixtures, written as users write macros, check it.
    scalacOptions ++= (
      if (scalaVersion.value.startsWith("2."))
        Seq("-Wconf:msg=The outer reference in this type test cannot be checked at run time&src=.*Fixtures[^/]*:e")
      else Seq.empty
    )
  )
  .jvmPlatform(Seq(versions.scala3), jvmOnlySettings)
  .dependsOn(hearth)
  .dependsOn(hearthMunit)
  // Next-LTS tier: 3.9 regression (LTS axis trick — scalaABIVersion matches hearth's LTS row)
  .customRow(true, None, Seq(versions.scala3), Seq(tierNextLts, VirtualAxis.jvm)) { p =>
    p.settings(scalaVersion := versions.scala3NextLts)
      .settings(noPublishSettings *)
      .settings(nextLtsSourceDirs *)
      .settings(
        ideSkipProject := true,
        bspEnabled := false,
        scalafmtOnCompile := false,
        scalacOptions ++= {
          val jar = (hearthCrossQuotes.jvm(versions.scala3) / Compile / packageBin).value
          Seq(
            s"-Xplugin:${jar.getAbsolutePath}",
            s"-Jdummy=${jar.lastModified}",
            s"-P:hearth.cross-quotes:logging=$logCrossQuotes"
          )
        }
      )
      .disablePlugins(MimaPlugin, WelcomePlugin)
  }
  // Next-LTS tier: 2.13.18 regression (uses scala2Axis for "2" suffix)
  .customRow(
    true,
    Seq(scala2Axis, tierNextLts, VirtualAxis.jvm),
    (p: Project) =>
      p.settings(scalaVersion := versions.scala213NextLts)
        .settings(noPublishSettings *)
        .settings(nextLtsSourceDirs *)
        .settings(ideSkipProject := true, bspEnabled := false, scalafmtOnCompile := false)
        .disablePlugins(MimaPlugin, WelcomePlugin)
  )
  // Next tier: 3.10 forward (no 2.13 — 3.10 drops cross-compilation)
  .customRow(true, None, Seq(versions.scala3), Seq(tierNext, VirtualAxis.jvm)) { p =>
    p.settings(scalaVersion := versions.scala3Next)
      .settings(noPublishSettings *)
      .settings(nextSourceDirs *)
      .settings(
        ideSkipProject := true,
        bspEnabled := false,
        scalafmtOnCompile := false,
        scalacOptions ++= {
          val jar = (hearthCrossQuotes.jvm(versions.scala3) / Compile / packageBin).value
          Seq(
            s"-Xplugin:${jar.getAbsolutePath}",
            s"-Jdummy=${jar.lastModified}",
            s"-P:hearth.cross-quotes:logging=$logCrossQuotes"
          )
        }
      )
      .disablePlugins(MimaPlugin, WelcomePlugin)
  }
  // Untyped cross-quotes rows: the same tests, with the old syntactic Scala 3 cross-quotes (opt-out from the default).
  .customRow(true, None, Seq(versions.scala3), Seq(tierUntypedCq, VirtualAxis.jvm)) { p =>
    p.settings(noPublishSettings *)
      .settings(untypedCqSourceDirs *)
      .settings(untypedCqJvmSourceDirs *)
      .settings(
        ideSkipProject := true,
        bspEnabled := false,
        scalafmtOnCompile := false,
        scalacOptions ++= crossQuotesPluginOptions(typed = false).value
      )
      .disablePlugins(MimaPlugin, WelcomePlugin)
  }
  .customRow(true, None, Seq(versions.scala3), Seq(tierUntypedCqNextLts, VirtualAxis.jvm)) { p =>
    p.settings(scalaVersion := versions.scala3NextLts)
      .settings(noPublishSettings *)
      .settings(untypedCqNextLtsSourceDirs *)
      .settings(untypedCqJvmSourceDirs *)
      .settings(
        ideSkipProject := true,
        bspEnabled := false,
        scalafmtOnCompile := false,
        scalacOptions ++= crossQuotesPluginOptions(typed = false).value
      )
      .disablePlugins(MimaPlugin, WelcomePlugin)
  }

// Test cross compilation: 2.13x3

lazy val hearthSandwichExamples213 = projectMatrix
  .in(file("hearth-sandwich-examples-213"))
  .defaultAxes(scala3DefaultAxes: _*)
  .pipe(Scala2Rows.jvmOnly(_, scala2Axis, scala2IdeSkip))
  .settings(settings *)
  .settings(publishSettings *)
  .settings(noPublishSettings *)
  .settings(mimaSettings *)
  .settings(
    moduleName := "hearth-sandwich-examples-213",
    name := "hearth-sandwich-examples-213",
    description := "Tests cases compiled with Scala 2.13 to test macros in 2.13x3 cross-compilation (non-publishable)"
  )

lazy val hearthSandwichExamples3 = projectMatrix
  .in(file("hearth-sandwich-examples-3"))
  .defaultAxes(scala3DefaultAxes: _*)
  .someVariations(List(versions.scala3), List(VirtualAxis.jvm))()
  .settings(settings *)
  .settings(publishSettings *)
  .settings(noPublishSettings *)
  .settings(mimaSettings *)
  .settings(
    moduleName := "hearth-sandwich-examples-3",
    name := "hearth-sandwich-examples-3",
    description := "Tests cases compiled with Scala 3 to test macros in 2.13x3 cross-compilation (non-publishable)"
  )
  .jvmPlatform(Seq(versions.scala3), jvmOnlySettings)
  // Next-LTS tier: 3.9 sandwich examples (LTS axis trick)
  .customRow(true, None, Seq(versions.scala3), Seq(tierNextLts, VirtualAxis.jvm)) { p =>
    p.settings(scalaVersion := versions.scala3NextLts)
      .settings(noPublishSettings *)
      .settings(ideSkipProject := true, bspEnabled := false, scalafmtOnCompile := false)
      .disablePlugins(MimaPlugin, WelcomePlugin)
  }

lazy val hearthSandwichTests = projectMatrix
  .in(file("hearth-sandwich-tests"))
  .defaultAxes(scala3DefaultAxes: _*)
  .someVariations(List(versions.scala3), List(VirtualAxis.jvm))(only1VersionInIDE *)
  .pipe(Scala2Rows.jvmOnly(_, scala2Axis, scala2IdeSkip))
  .settings(settings *)
  .settings(publishSettings *)
  .settings(noPublishSettings *)
  .settings(dependencies *)
  .settings(mimaSettings *)
  .settings(
    moduleName := "hearth-sandwich-tests",
    name := "hearth-sandwich-tests",
    description := "Tests macros in 2.13x3 cross-compilation (non-publishable)"
  )
  .jvmPlatform(Seq(versions.scala3), jvmOnlySettings)
  .dependsOn(hearth % s"$Test->$Test;$Compile->$Compile")
  .dependsOn(hearthSandwichExamples213 % s"$Test->$Test;$Compile->$Compile")
  .dependsOn(hearthSandwichExamples3 % s"$Test->$Test;$Compile->$Compile")
  .dependsOn(hearthTests % s"$Test->$Test;$Compile->$Compile")
  // Next-LTS tier: 3.9 sandwich (Scala 3 only — 2.13 can't consume 3.9)
  .customRow(true, None, Seq(versions.scala3), Seq(tierNextLts, VirtualAxis.jvm)) { p =>
    p.settings(scalaVersion := versions.scala3NextLts)
      .settings(noPublishSettings *)
      .settings(ideSkipProject := true, bspEnabled := false, scalafmtOnCompile := false)
      .disablePlugins(MimaPlugin, WelcomePlugin)
  }

// Test that macros compiled with scala-reflect expand in code without it, as in every project using a macro library

lazy val hearthTestsWithoutScalaReflect = projectMatrix
  .in(file("hearth-tests-without-scala-reflect"))
  .defaultAxes(scala3DefaultAxes: _*)
  .pipe(Scala2Rows.jvmOnly(_, scala2Axis, scala2IdeSkip))
  .settings(settings *)
  .settings(publishSettings *)
  .settings(noPublishSettings *)
  .settings(mimaSettings *)
  .settings(
    moduleName := "hearth-tests-without-scala-reflect",
    name := "hearth-tests-without-scala-reflect",
    description := "Tests macros from hearth-tests expanded in a module without scala-reflect (non-publishable)",
    // deliberately without `dependencies`: they put scala-reflect on the classpath
    allowUnsafeScalaLibUpgrade := true,
    // no test here declares parameters, so every reported one comes from a macro expansion
    Test / scalacOptions ++= Seq("-Wunused:params", "-Wconf:cat=unused-params:e"),
    Test / compile := (Test / compile)
      .dependsOn(Def.task {
        val withScalaReflect =
          (Test / dependencyClasspath).value.map(_.data.getName).filter(_.startsWith("scala-reflect"))
        if (withScalaReflect.nonEmpty)
          sys.error(s"scala-reflect must not be on the test classpath, found: ${withScalaReflect.mkString(", ")}")
      })
      .value
  )
  .dependsOn(hearthTests % s"$Compile->$Compile")

lazy val hearthTestsUnusedNowarn = projectMatrix
  .in(file("hearth-tests-unused-nowarn"))
  .defaultAxes(scala3DefaultAxes: _*)
  .pipe(Scala2Rows.jvmOnly(_, scala2Axis, scala2IdeSkip))
  .settings(settings *)
  .settings(publishSettings *)
  .settings(noPublishSettings *)
  .settings(dependencies *)
  .settings(mimaSettings *)
  .settings(
    moduleName := "hearth-tests-unused-nowarn",
    name := "hearth-tests-unused-nowarn",
    description := "Tests that Scala 2 cross-quotes compile in builds reporting unused @nowarn (non-publishable)",
    // Cross-quotes expand in the code of macro authors, whose builds may report every `@nowarn` that suppresses nothing
    // (`-Wunused:nowarn`, enabled e.g. by sbt-tpolecat), while what the expansions trigger still has to be suppressed.
    // Hearth's own modules cannot check it: their hand-written `@nowarn`s are there for Scala 3.
    scalacOptions ++= Seq("-Wunused:nowarn", "-Wunused:params", "-Xlint:implicit-recursion")
  )
  .dependsOn(hearth)
  .dependsOn(hearthMunit % Test)
  // Next-LTS tier: 2.13.18, whose compiler's suppressions take one more parameter than 2.13.16's
  .customRow(
    true,
    Seq(scala2Axis, tierNextLts, VirtualAxis.jvm),
    (p: Project) =>
      p.settings(scalaVersion := versions.scala213NextLts)
        .settings(noPublishSettings *)
        .settings(ideSkipProject := true, bspEnabled := false, scalafmtOnCompile := false)
        .disablePlugins(MimaPlugin, WelcomePlugin)
  )

// Test that an application can ship only hearth-runtime: hearth-compiletime is `Provided`, so it is on the compile
// classpath (where the macros of hearth-runtime find it) but not on the runtime one, the fat JAR, or the linkers' input.

val runtimeOnlyAppJvm: Project => Project = _.settings(
  assembly / mainClass := Some("example.Main"),
  checkRuntimeOnlyApp := RuntimeOnlyAppCheck.checkFatJar(
    assembly.value,
    RuntimeOnlyAppCheck.compileOnlyEntries.value,
    streams.value.log
  )
)
// The Scala.js and Scala Native linkers read `Compile / fullClasspath`, which (unlike compilation) does not need the
// `Provided` dependencies.
val runtimeOnlyAppLinked: Project => Project = _.settings(
  Compile / fullClasspath := (Runtime / fullClasspath).value,
  checkRuntimeOnlyApp := {
    RuntimeOnlyAppCheck.checkLinkerClasspath(
      (Compile / fullClasspath).value.files,
      RuntimeOnlyAppCheck.compileOnlyEntries.value
    )
    (Compile / run).toTask("").value
  }
)
val runtimeOnlyAppJs: Project => Project = p =>
  runtimeOnlyAppLinked(p).settings(scalaJSUseMainModuleInitializer := true)

lazy val hearthRuntimeOnlyTests = projectMatrix
  .in(file("hearth-runtime-only-tests"))
  .defaultAxes(scala3DefaultAxes: _*)
  .someVariations(List(versions.scala3), versions.platforms)(
    (only1VersionInIDE ++ List(
      MatrixAction.ForPlatform(VirtualAxis.jvm).Configure(runtimeOnlyAppJvm),
      MatrixAction.ForPlatform(VirtualAxis.js).Configure(runtimeOnlyAppJs),
      MatrixAction.ForPlatform(VirtualAxis.native).Configure(runtimeOnlyAppLinked)
    )) *
  )
  .pipe(
    Scala2Rows.allPlatforms(
      _,
      scala2Axis,
      scala2IdeSkip,
      configJvm = runtimeOnlyAppJvm,
      configJs = runtimeOnlyAppJs,
      configNat = runtimeOnlyAppLinked
    )
  )
  .disablePlugins(WelcomePlugin)
  .settings(settings *)
  .settings(publishSettings *)
  .settings(noPublishSettings *)
  .settings(mimaSettings *)
  .settings(
    moduleName := "hearth-runtime-only-tests",
    name := "hearth-runtime-only-tests",
    description := "Tests that an application can ship only hearth-runtime (non-publishable)",
    Test / test := (Test / test).dependsOn(checkRuntimeOnlyApp).value
  )
  .jvmPlatform(Seq(versions.scala3), jvmOnlySettings)
  .dependsOn(hearthRuntime)
  .dependsOn(hearthCompiletime % "provided")

// Modules for debugging cross-quotes, better-printers, etc while minimizing the number of code to recompile

lazy val debugHearthBetterPrinters = projectMatrix
  .in(file("debug-hearth-better-printers"))
  .defaultAxes(scala3DefaultAxes: _*)
  .someVariations(List(versions.scala3), List(VirtualAxis.jvm))(only1VersionInIDE *)
  .pipe(Scala2Rows.jvmOnly(_, scala2Axis, scala2IdeSkip))
  .settings(settings *)
  .settings(publishSettings *)
  .settings(noPublishSettings *)
  .settings(mimaSettings *)
  .settings(
    moduleName := "debug-hearth-better-printers",
    name := "debug-hearth-better-printers",
    description := "Debugging module for hearth-better-printers, intended to recompile as little as possible when working on better-printers issue, should not be published not contain any commited code"
  )
  .jvmPlatform(Seq(versions.scala3), jvmOnlySettings)
  .dependsOn(hearthBetterPrinters)

lazy val debugHearth = projectMatrix
  .in(file("debug-hearth"))
  .defaultAxes(scala3DefaultAxes: _*)
  .someVariations(List(versions.scala3), List(VirtualAxis.jvm))(only1VersionInIDE *)
  .pipe(Scala2Rows.jvmOnly(_, scala2Axis, scala2IdeSkip))
  .settings(settings *)
  .settings(publishSettings *)
  .settings(noPublishSettings *)
  .settings(mimaSettings *)
  .settings(
    moduleName := "debug-hearth",
    name := "debug-hearth",
    description := "Debugging module for hearth, intended to recompile as little as possible when working on hearth issue, should not be published not contain any commited code"
  )
  .jvmPlatform(Seq(versions.scala3), jvmOnlySettings)
  .dependsOn(hearth)

// when having memory/GC-related errors during build, uncommenting this may be useful:
Global / concurrentRestrictions := Seq(
  Tags.limit(Tags.Compile, 2) // only 2 compilations at once
)

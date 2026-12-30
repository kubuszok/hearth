package hearth

/** Exact Hearth version.
  *
  * Used internally only to report the version of Hearth that was used to compile the code in errors.
  *
  * @since 0.1.0
  */
final case class HearthVersion(version: String, languageVersion: LanguageVersion, platform: Platform) {

  override def toString: String = s"Hearth $version ($languageVersion, $platform)"
}
object HearthVersion {

  /** The version of the `hearth-runtime` artifact that this class was loaded from, if it was loaded from its jar.
    *
    * `hearth-runtime` and `hearth-compiletime` are always released together, so it is also the version of Hearth that
    * expands macros.
    */
  def byHearthLibrary: Option[HearthVersion] = libraryJarName(HearthVersion).flatMap(fromJarName)

  private[hearth] def fromJarName(jarName: String): Option[HearthVersion] = jarName match {
    case s"hearth-runtime_2.13-$version.jar" => Some(HearthVersion(version, LanguageVersion.Scala2_13, Platform.Jvm))
    case s"hearth-runtime_3-$version.jar"    => Some(HearthVersion(version, LanguageVersion.Scala3, Platform.Jvm))
    case s"hearth-runtime_sjs1_2.13-$version.jar" =>
      Some(HearthVersion(version, LanguageVersion.Scala2_13, Platform.Js))
    case s"hearth-runtime_sjs1_3-$version.jar" => Some(HearthVersion(version, LanguageVersion.Scala3, Platform.Js))
    case s"hearth-runtime_native0.5_2.13-$version.jar" =>
      Some(HearthVersion(version, LanguageVersion.Scala2_13, Platform.Native))
    case s"hearth-runtime_native0.5_3-$version.jar" =>
      Some(HearthVersion(version, LanguageVersion.Scala3, Platform.Native))
    case _ => None
  }

  private def libraryJarName(ctx: Any): Option[String] = LibraryJar.nameOf(ctx)
}

private[hearth] object LibraryJar {

  /** File name of the jar that the class of `ctx` was loaded from, if it can be told.
    *
    * Since Scala 3.10.2 the macro class loader defines classes without a `CodeSource` location
    * (https://github.com/scala/scala3/issues/27681), so the URL of the class file itself (`memory:/.../name.jar...`
    * there, `jar:file:/.../name.jar!/...` elsewhere) is the fallback.
    */
  def nameOf(ctx: Any): Option[String] = scala.util
    .Try {
      val cls = ctx.getClass
      val fromCodeSource = Option(cls.getProtectionDomain)
        .flatMap(domain => Option(domain.getCodeSource))
        .flatMap(source => Option(source.getLocation))
        .map(_.toString)
        .map(library => library.substring(library.lastIndexOf('/') + 1))
      def fromClassFile = Option(cls.getResource("/" + cls.getName.replace('.', '/') + ".class"))
        .flatMap(url => jarNameInUrl(url.toString))
      fromCodeSource.orElse(fromClassFile)
    }
    .toOption
    .flatten

  def jarNameInUrl(url: String): Option[String] = jarFileName.findFirstIn(url)

  private val jarFileName = "[^/\\\\:(!]+\\.jar".r
}

/** Exact JDK version.
  *
  * Uses tools available only in the JVM runtime, so it should be used either only on JVM Scala or in code that is used
  * only for macros (does not actually link to Scala.js/Scala Native).
  *
  * @since 0.1.0
  */
final case class JDKVersion(major: Int, minor: Int) {

  override def toString: String = s"JDK $major.$minor"
}

/** Exact JDK version.
  *
  * Uses tools available only in the JVM runtime, so it should be used either only on JVM Scala or in code that is used
  * only for macros (does not actually link to Scala.js/Scala Native).
  *
  * @since 0.1.0
  */
object JDKVersion extends JDKVersionsCompanionCompat {

  lazy val runtimeJDKVersion: JDKVersion = {
    val major = 1
    val minor = fromRuntimeApi
      .orElse(fromProps)
      .orElse(fromClassVersion)
      .getOrElse(throw new RuntimeException("Cannot determine Java version"))
    JDKVersion(major, minor)
  }

  // Try JDK 9+ API via reflection to stay binary-compatible with JDK 8.
  // MUST be lazy (not an eager `val`): as an object-init `val` it makes `JDKVersion`'s companion `<init>` reference
  // java.lang.reflect.Method, which fails to link on Scala.js / Scala Native whenever any cross-platform code merely
  // references `JDKVersion` (e.g. constructing a value). As a lazy val the reflection lives in the lazy initializer,
  // reachable only via `runtimeJDKVersion` (JVM-only by usage), so it is dead-code-eliminated on JS/Native.
  private lazy val fromRuntimeApi: Option[Int] =
    try {
      val rt = classOf[java.lang.Runtime]
      val vMethod = rt.getMethod("version")
      val vObj = vMethod.invoke(Runtime.getRuntime)
      val fMethod = vObj.getClass.getMethod("feature")
      Some(fMethod.invoke(vObj).asInstanceOf[Integer].intValue)
    } catch {
      case _: Throwable => None
    }

  private def parseSpecOrVersion(s: String): Option[Int] = {
    // keep only digits and dots at the start (handles "23-ea+7")
    val head = s.takeWhile(ch => ch.isDigit || ch == '.')
    val parts = head.split("\\.", -1).toList
    parts match {
      case "1" :: minor :: _ if minor.forall(_.isDigit) => Some(minor.toInt) // "1.8" -> 8
      case major :: _ if major.forall(_.isDigit)        => Some(major.toInt) // "11"  -> 11
      case _                                            => None
    }
  }

  private def fromProps: Option[Int] =
    sys.props
      .get("java.specification.version")
      .flatMap(parseSpecOrVersion)
      .orElse(sys.props.get("java.version").flatMap(parseSpecOrVersion))

  private def fromClassVersion: Option[Int] =
    sys.props.get("java.class.version").flatMap { s =>
      val head = s.takeWhile(ch => ch.isDigit || ch == '.')
      if (head.nonEmpty) {
        val major = math.floor(head.toDouble).toInt
        Some(major - 44) // classfile major -> feature
      } else None
    }

  implicit val ordering: Ordering[JDKVersion] = Ordering.by((v: JDKVersion) => (v.major, v.minor))
}

/** Exact Scala version.
  *
  * Uses heuristics since classpath can contain both Scala 2.13 and Scala 3 standard libraries at once.
  *
  * Uses tools available only in the JVM runtime, so it should be used either only on JVM Scala or in code that is used
  * only for macros (does not actually link to Scala.js/Scala Native).
  *
  * @since 0.1.0
  */
final case class ScalaVersion(major: Int, minor: Int, patch: Int) {

  /** True iff this version resolves to Scala 2.13.
    *
    * @since 0.1.0
    */
  def isScala2_13: Boolean = toLanguageVersion == LanguageVersion.Scala2_13

  /** True iff this version resolves to Scala 3.
    *
    * @since 0.1.0
    */
  def isScala3: Boolean = toLanguageVersion == LanguageVersion.Scala3

  /** Coarsens this exact version to a [[LanguageVersion]]; throws on an unsupported major version.
    *
    * @since 0.1.0
    */
  def toLanguageVersion: LanguageVersion = this match {
    case ScalaVersion(2, 13, _) => LanguageVersion.Scala2_13
    case ScalaVersion(3, _, _)  => LanguageVersion.Scala3
    case _                      => throw new RuntimeException(s"Unsupported Scala version: $major.$minor.$patch")
  }

  override def toString: String = s"Scala $major.$minor.$patch"
}

/** Exact Scala version.
  *
  * Uses heuristics since classpath can contain both Scala 2.13 and Scala 3 standard libraries at once.
  *
  * Uses tools available only in the JVM runtime, so it should be used either only on JVM Scala or in code that is used
  * only for macros (does not actually link to Scala.js/Scala Native).
  *
  * @since 0.1.0
  */
object ScalaVersion extends ScalaVersionsCompanionCompat {

  /** Pass blackbox.Context or Quotes to resolve the version from the library. */
  def byScalaLibrary(ctx: Any): ScalaVersion =
    matchScala3Library
      .orElse(matchScala2Library)
      .applyOrElse(
        libraryJarName(ctx).getOrElse("<unknown location>"),
        (library: String) => throw new RuntimeException(s"Cannot resolve Scala version from library: $library")
      )

  /** Pass blackbox.Context or something from Scala 2 standard library to resolve the version. */
  def resolveByScala2Library(ctx: Any): Option[ScalaVersion] = libraryJarName(ctx).flatMap(matchScala2Library.lift)

  /** Pass Quotes or something from Scala 3 standard library to resolve the version. */
  def resolveByScala3Library(ctx: Any): Option[ScalaVersion] = libraryJarName(ctx).flatMap(matchScala3Library.lift)

  /** Resolves the runtime Scala version. It does not have to be the same as the compiler version.
    *
    * Throws when the runtime is Scala 3 but its version cannot be told: `scala.util.Properties.versionNumberString`
    * would report the version of the Scala 2.13 standard library that Scala 3 (before 3.8) uses.
    */
  lazy val byJVMRuntime: ScalaVersion = {
    val scala3Marker = scala.util.Try(java.lang.Class.forName("scala.util.NotGiven$").getField("MODULE$").get(null))
    scala3Marker.toOption
      .flatMap(marker => libraryJarName(marker).flatMap(matchScala3Library.orElse(matchScala2Library).lift))
      .orElse(byScala3Compiler)
      .getOrElse {
        val versionString = scala.util.Properties.versionNumberString
        parseVersionString(versionString) match {
          case Some(version) if scala3Marker.isFailure || version.isScala3 => version
          case _                                                           =>
            throw new RuntimeException(
              s"Cannot resolve the Scala 3 version: its library's jar name is unknown, the Scala 3 compiler is not on the classpath, and scala.util.Properties reports the version of the Scala 2.13 standard library ($versionString)",
              scala3Marker.failed.toOption.orNull
            )
        }
      }
  }

  /** The version of the Scala 3 compiler on the classpath, from its own `dotty.tools.dotc.config.Properties`.
    *
    * In a Scala 3 macro it is the compiler expanding the macro. It does not depend on the name of the jar the compiler
    * was loaded from, which compilers' class loaders do not always expose.
    */
  private[hearth] def byScala3Compiler: Option[ScalaVersion] = scala.util
    .Try {
      val properties = java.lang.Class.forName("dotty.tools.dotc.config.Properties$")
      val module = properties.getField("MODULE$").get(null)
      properties.getMethod("versionNumberString").invoke(module).asInstanceOf[String]
    }
    .toOption
    .flatMap(parseVersionString)

  private def parseVersionString(versionString: String): Option[ScalaVersion] = versionString match {
    case s"$major.$minor.$patch" =>
      scala.util.Try(ScalaVersion(major.toInt, minor.toInt, patchVersion(patch))).toOption
    case _ => None
  }

  implicit val ordering: Ordering[ScalaVersion] = Ordering.by((v: ScalaVersion) => (v.major, v.minor, v.patch))

  // Strip suffixes like "-RC2", "-M1", "-NIGHTLY", etc. from version strings
  private def patchVersion(patch: String): Int = {
    val digits = patch.takeWhile(_.isDigit)
    require(digits.nonEmpty, s"Invalid patch version: $patch")
    digits.toInt
  }

  private def libraryJarName(ctx: Any): Option[String] = LibraryJar.nameOf(ctx)

  private val matchScala2Library: PartialFunction[String, ScalaVersion] = {
    // when using e.g. blackbox.Context
    case s"scala-compiler-$major.$minor.$patch.jar" => ScalaVersion(major.toInt, minor.toInt, patchVersion(patch))
    case s"scala-reflect-$major.$minor.$patch.jar"  => ScalaVersion(major.toInt, minor.toInt, patchVersion(patch))
    // when it's something from regular Scala 2 library
    case s"scala-library-$major.$minor.$patch.jar" => ScalaVersion(major.toInt, minor.toInt, patchVersion(patch))
  }

  private val matchScala3Library: PartialFunction[String, ScalaVersion] = {
    // when using e.g. scala.quotes.runtime.impl.QuotesImpl
    case s"scala3-compiler_3-$major.$minor.$patch.jar" => ScalaVersion(major.toInt, minor.toInt, patchVersion(patch))
    // when passing something Scala-3 specific that is NOT a part of 2.13 stdlib
    case s"scala3-library_3-$major.$minor.$patch.jar" => ScalaVersion(major.toInt, minor.toInt, patchVersion(patch))
  }
}

/** Language version: Scala 2.13, Scala 3.
  *
  * If not provided by [[ScalaVersion]], we can only resolve with that version Hearth was compiled with, since runtime
  * on Scala.js/Scala Native does not contain the necessary tools to resolve the version.
  *
  * @since 0.1.0
  */
sealed trait LanguageVersion extends Product with Serializable {

  /** True iff this is Scala 2.13 - the predicate macro authors call for cross-version branching.
    *
    * @since 0.1.0
    */
  final def isScala2_13: Boolean = this == LanguageVersion.Scala2_13

  /** True iff this is Scala 3 - the predicate macro authors call for cross-version branching.
    *
    * @since 0.1.0
    */
  final def isScala3: Boolean = this == LanguageVersion.Scala3

  final override def toString: String = this match {
    case LanguageVersion.Scala2_13 => "Scala 2.13"
    case LanguageVersion.Scala3    => "Scala 3"
  }
}

/** Language version: Scala 2.13, Scala 3.
  *
  * If not provided by [[ScalaVersion]], we can only resolve with that version Hearth was compiled with, since runtime
  * on Scala.js/Scala Native does not contain the necessary tools to resolve the version.
  *
  * @since 0.1.0
  */
object LanguageVersion extends LanguageVersionCompanionCompat {

  /** Scala 2.13.
    *
    * @since 0.1.0
    */
  case object Scala2_13 extends LanguageVersion

  /** Scala 3.
    *
    * @since 0.1.0
    */
  case object Scala3 extends LanguageVersion

  implicit val ordering: Ordering[LanguageVersion] = Ordering.by {
    case Scala2_13 => 0
    case Scala3    => 1
  }
}

/** Which platform we are currently compiling for.
  *
  * @since 0.1.0
  */
sealed trait Platform extends Product with Serializable {

  /** Whether we are compiling for the JVM platform. */
  final def isJvm: Boolean = this == Platform.Jvm

  /** Whether we are compiling for the Scala JS platform. */
  final def isJs: Boolean = this == Platform.Js

  /** Whether we are compiling for the Scala Native platform. */
  final def isNative: Boolean = this == Platform.Native
}

/** Which platform we are currently compiling for.
  *
  * @since 0.1.0
  */
object Platform extends PlatformCompanionCompat {

  /** JVM platform. */
  case object Jvm extends Platform

  /** Scala JS platform. */
  case object Js extends Platform

  /** Scala Native platform. */
  case object Native extends Platform
}

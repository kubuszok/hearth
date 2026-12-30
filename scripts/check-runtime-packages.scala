//> using scala 3.3.9
//> using jvm 17

// Checks the FAQ's tables that sort the packages of the published modules into "used at runtime", "used at runtime,
// but probably only in tests" and "used only during macro expansion":
//
//  1. every package of every published module is in the tables, and the tables list no package that no longer exists,
//  2. (when compiled test classes are passed) the code that macros expanded into, inside test classes, refers only to
//     packages that the tables say are needed at runtime - otherwise users who remove the compile-time packages from
//     their fat JARs, as the FAQ suggests, would get a NoClassDefFoundError,
//  3. (when a target of the published modules is passed) the classes that the tables say are needed at runtime refer
//     only to classes needed at runtime, the standard library and the module's runtime dependencies - for the same
//     reason: a runtime class that needs a compile-time class breaks as soon as the compile-time packages are removed.
//
// Usage (from the repository root, after compiling the tests):
//
//   scala-cli run scripts/check-runtime-packages.scala -- \
//     --test-classes hearth-tests/target/jvm-3/test-classes \
//     --own-classes hearth-tests/target/jvm-3/classes
//
// `--test-classes` are checked; `--own-classes` are classes of the test module itself (fixtures, example types), which
// share packages with the library, so references to them are not references to the library. Both can be repeated.
//
//   scala-cli run scripts/check-runtime-packages.scala -- --published-target jvm-3
//
// `--published-target` names the directory in `<module>/target` with the compiled classes of every published module
// (`jvm-2`, `jvm-3`), and can be repeated. Without any flags, only check 1 runs.
//
// A downstream library can reuse this script by changing the configuration below.

import java.io.{ByteArrayInputStream, DataInputStream}
import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*

// Configuration

val faqFile = Paths.get("docs/user-guide/faq.md")
val sectionHeading = "## Which parts of Hearth end up in my application at runtime?"

sealed trait Group
object Group {
  case object Runtime extends Group
  case object TestOnly extends Group
  case object CompileTimeOnly extends Group
}
val groupHeadings: List[(String, Group)] = List(
  "### Used at runtime: keep" -> Group.Runtime,
  "### Used at runtime, but probably only in tests" -> Group.TestOnly,
  "### Used only during macro expansion" -> Group.CompileTimeOnly
)

val rootPackage = "hearth"

// Test modules are not published, so they never end up in users' fat JARs.
def isPublished(moduleName: String): Boolean =
  !moduleName.contains("tests") && !moduleName.contains("examples")

// Whole artifacts with a known purpose, whose own tests call them directly at runtime, so references to them from test
// classes do not come from expanded macros: micro-FP is meant for macro code only, MUnit suites only for tests.
val artifactsIgnoredInTestClasses: Set[String] = Set("hearth-micro-fp", "hearth-munit")

// Unit tests that call compile-time-only APIs directly, rather than through a macro.
val specsCallingCompileTimeApisDirectly: Set[String] = Set(
  "hearth.cq.MacroAdaptersCallSpec",
  "hearth.internal.runtime.MacroImplementationLoaderSpec",
  "hearth.std.ProviderResultSpec",
  "hearth.std.RulesSpec"
)

// The root package mixes both kinds of classes, so its classes needed at runtime are listed by name (their companions
// and nested classes included). Other classes of the root package are checked only when a listed class refers to them.
val rootPackageClassesNeededAtRuntime: Map[String, (Group, Set[String])] = Map(
  "hearth-runtime" -> (Group.Runtime, Set("HearthVersion", "JDKVersion", "ScalaVersion", "LanguageVersion", "Platform")),
  "hearth-munit" -> (Group.TestOnly, Set("Suite", "MacroSuite", "ScalaCheckSuite"))
)

// Libraries that a module's classes needed at runtime may use, besides the standard library: the dependencies that a
// user gets together with the module anyway. MUnit suites run only in tests, where nobody removes micro-FP from the
// classpath, so they may use it to compare values.
val runtimeDependenciesOfModule: Map[String, List[String]] = Map(
  "hearth-munit" -> List("munit/", "org/scalacheck/", "hearth/fp/")
)

// CI compiles the JVM rows with coverage enabled, and on Scala 2 the instrumented classes call scoverage's runtime.
// Published artifacts are compiled without it.
val coverageRuntimePackages: List[String] = List("scoverage/")

// Published packages

val publishedModules: List[Path] = Files
  .list(Paths.get("."))
  .iterator()
  .asScala
  .filter(dir => dir.getFileName.toString.startsWith("hearth") && Files.isDirectory(dir.resolve("src/main")))
  .filter(dir => isPublished(dir.getFileName.toString))
  .toList
  .sortBy(_.getFileName.toString)

// Sources live in `src/main/scala`, `src/main/scala-2`, `src/main/scalajvm`, etc., all following the
// directory-per-package convention, so the path relative to such a root is the package name.
def packagesOf(module: Path): Set[String] = {
  val main = module.resolve("src/main")
  Files
    .list(main)
    .iterator()
    .asScala
    .filter(root => root.getFileName.toString.startsWith("scala"))
    .flatMap { sourceRoot =>
      Files
        .walk(sourceRoot)
        .iterator()
        .asScala
        .filter(_.toString.endsWith(".scala"))
        .map(file => sourceRoot.relativize(file.getParent).iterator().asScala.mkString("."))
    }
    .filter(_.nonEmpty)
    .toSet
}

val packagesByModule: Map[String, Set[String]] =
  publishedModules.map(module => module.getFileName.toString -> packagesOf(module)).toMap
val allPackages = packagesByModule.values.flatten.toSet

// The FAQ tables

val faqSection: List[String] = {
  val lines = Files.readAllLines(faqFile).asScala.toList
  val fromHeading = lines.dropWhile(line => !line.startsWith(sectionHeading))
  if (fromHeading.isEmpty) {
    System.err.println(s"Cannot find the section '$sectionHeading' in $faqFile")
    sys.exit(1)
  }
  fromHeading.head :: fromHeading.tail.takeWhile(line => !line.startsWith("## "))
}

val backticked = """`([^`]+)`""".r
val packageName = """hearth(\.[a-z_]+)*""".r

// Only the first column lists packages: the "Artifact" column also says `hearth`, which must not count as a listing.
def packagesInFirstColumn(line: String): List[String] =
  if (line.startsWith("|") && !line.startsWith("|--")) {
    val firstCell = line.split('|').lift(1).getOrElse("")
    backticked.findAllMatchIn(firstCell).map(_.group(1)).filter(packageName.matches).toList
  } else Nil

val listedPackages: Map[String, Group] = {
  val (_, listed) = faqSection.foldLeft((Option.empty[Group], Map.empty[String, Group])) {
    case ((_, listed), line) if line.startsWith("### ") =>
      (groupHeadings.collectFirst { case (heading, group) if line.startsWith(heading) => group }, listed)
    case ((Some(group), listed), line) =>
      (Some(group), listed ++ packagesInFirstColumn(line).map(_ -> group))
    case ((None, listed), _) =>
      (None, listed)
  }
  listed
}

val mentionedTokens: Set[String] = faqSection.flatMap(line => backticked.findAllMatchIn(line).map(_.group(1))).toSet

// Listing a package covers its subpackages, so the FAQ does not have to change whenever one is added - except for the
// root package, which only covers the classes directly in it.
def groupOf(pkg: String): Option[Group] =
  listedPackages.get(pkg).orElse {
    listedPackages.toList
      .collect { case (listed, group) if listed != rootPackage && pkg.startsWith(listed + ".") => listed -> group }
      .sortBy(-_._1.length)
      .headOption
      .map(_._2)
  }

// Check 1: the tables cover the published packages

val unclassified = for {
  (module, packages) <- packagesByModule.toList.sortBy(_._1)
  pkg <- packages.toList.sorted
  if groupOf(pkg).isEmpty
} yield s"$pkg (module $module)"

val stale = listedPackages.keys.toList.sorted.filterNot(allPackages)

val unmentionedModules = packagesByModule.keys.toList.sorted.filterNot(mentionedTokens)

// Check 2: expanded macros refer only to runtime packages

def classFilesIn(dir: Path): List[Path] =
  Files.walk(dir).iterator().asScala.filter(_.toString.endsWith(".class")).toList

def internalName(dir: Path, classFile: Path): String =
  dir.relativize(classFile).iterator().asScala.mkString("/").stripSuffix(".class")

def topLevelClassName(internalName: String): String =
  internalName.takeWhile(_ != '$').replace('/', '.')

def packageOfInternalName(internalName: String): String =
  internalName.split('/').dropRight(1).mkString(".")

val descriptorReference = """L([A-Za-z_$][\w$]*(?:/[\w$]+)+)[;<]""".r

// The constant pool lists every class the code uses: in `Class` entries (instantiation, calls, casts) and in
// descriptors and generic signatures (field, parameter and result types). String literals are skipped, since a message
// may contain anything that looks like a descriptor.
def referencedClasses(classFile: Path): Set[String] = {
  val in = new DataInputStream(new ByteArrayInputStream(Files.readAllBytes(classFile)))
  in.skipBytes(8) // magic, minor and major version
  val count = in.readUnsignedShort()
  val utf8 = Array.ofDim[String](count)
  val classNameIndices = List.newBuilder[Int]
  val stringLiteralIndices = Set.newBuilder[Int]
  var index = 1
  while (index < count) {
    in.readUnsignedByte() match {
      case 1                                  => utf8(index) = in.readUTF()
      case 7                                  => classNameIndices += in.readUnsignedShort()
      case 8                                  => stringLiteralIndices += in.readUnsignedShort()
      case 16 | 19 | 20                       => in.skipBytes(2)
      case 15                                 => in.skipBytes(3)
      case 3 | 4 | 9 | 10 | 11 | 12 | 17 | 18 => in.skipBytes(4)
      case 5 | 6                              => in.skipBytes(8); index += 1 // longs and doubles take two slots
      case tag => throw new IllegalStateException(s"Unknown constant pool tag $tag in $classFile")
    }
    index += 1
  }
  val stringLiterals = stringLiteralIndices.result()
  // Arrays of classes are `Class` entries too, e.g. `[Lhearth/data/Data;`.
  val fromClassEntries = classNameIndices.result().map(utf8(_)).map { name =>
    if (name.startsWith("[")) descriptorReference.findFirstMatchIn(name).fold(name)(_.group(1)) else name
  }
  val fromDescriptors = utf8.indices.iterator
    .filter(i => utf8(i) != null && !stringLiterals(i))
    .flatMap(i => descriptorReference.findAllMatchIn(utf8(i)).map(_.group(1)))
  (fromClassEntries.filterNot(_.startsWith("[")) ++ fromDescriptors).toSet
}

def isHearthClass(internalName: String): Boolean = internalName.startsWith(rootPackage + "/")

def directoriesAfter(flag: String, args: List[String]): List[Path] = args
  .sliding(2)
  .collect { case List(`flag`, dir) => Paths.get(dir) }
  .toList

def isOnlyInIgnoredArtifacts(pkg: String): Boolean = {
  val modules = packagesByModule.collect { case (module, packages) if packages(pkg) => module }
  modules.nonEmpty && modules.forall(artifactsIgnoredInTestClasses)
}

def referencesToCompileTimePackages(testClassDirs: List[Path], ownClassDirs: List[Path]): List[String] = {
  val ownClasses = (testClassDirs ++ ownClassDirs).flatMap(dir => classFilesIn(dir).map(internalName(dir, _))).toSet
  val references = for {
    dir <- testClassDirs
    classFile <- classFilesIn(dir)
    from = topLevelClassName(internalName(dir, classFile))
    if !specsCallingCompileTimeApisDirectly(from)
    referenced <- referencedClasses(classFile)
    if isHearthClass(referenced) && !ownClasses(referenced)
    pkg = packageOfInternalName(referenced)
    if !isOnlyInIgnoredArtifacts(pkg)
    group = groupOf(pkg)
    if !group.contains(Group.Runtime) && !group.contains(Group.TestOnly)
  } yield (referenced.replace('/', '.'), group, from)
  references
    .groupBy { case (referenced, group, _) => (referenced, group) }
    .toList
    .sortBy(_._1._1)
    .map { case ((referenced, group), usages) =>
      val groupName = group.fold("not in the tables")(_ => "used only during macro expansion")
      s"$referenced ($groupName), referred to from: ${usages.map(_._3).distinct.sorted.mkString(", ")}"
    }
}

// Check 3: classes needed at runtime refer only to classes needed at runtime

// The standard library is what every Scala program has at runtime: the JDK, scala-library and (on Scala 3)
// scala3-library. This script runs on Scala 3, so it has exactly these on its classpath - unlike scala-reflect or
// scala3-compiler, which are compile-time dependencies of Hearth and are usually missing at runtime.
val standardLibraryLoader: ClassLoader = classOf[scala.quoted.Quotes].getClassLoader
def isInStandardLibrary(internalName: String): Boolean =
  Option(standardLibraryLoader.getResource(internalName + ".class")).exists { url =>
    val location = url.toString
    location.startsWith("jrt:") || location.contains("/scala-library-") || location.contains("/scala3-library_3-")
  }

def isRuntimeDependency(module: String, internalName: String): Boolean =
  (coverageRuntimePackages ++ runtimeDependenciesOfModule.getOrElse(module, Nil)).exists(internalName.startsWith)

final case class PublishedClass(module: String, internalName: String, file: Path)

def publishedClassesIn(target: String): Either[List[Path], Map[String, PublishedClass]] = {
  val dirs = publishedModules.map(module => module -> module.resolve("target").resolve(target).resolve("classes"))
  val missing = dirs.collect { case (_, dir) if !Files.isDirectory(dir) => dir }
  if (missing.nonEmpty) Left(missing)
  else
    Right((for {
      (module, dir) <- dirs
      classFile <- classFilesIn(dir)
      name = internalName(dir, classFile)
    } yield name -> PublishedClass(module.getFileName.toString, name, classFile)).toMap)
}

def topLevelSimpleName(internalName: String): String =
  internalName.split('/').last.takeWhile(_ != '$')

def isInRootPackage(internalName: String): Boolean = packageOfInternalName(internalName) == rootPackage

// None: a class of the root package that is not listed - needed at runtime only if a listed class refers to it.
def groupOfClass(cls: PublishedClass): Option[Group] =
  if (isInRootPackage(cls.internalName))
    rootPackageClassesNeededAtRuntime.get(cls.module).collect {
      case (group, names) if names(topLevelSimpleName(cls.internalName)) => group
    }
  else groupOf(packageOfInternalName(cls.internalName))

def isNeededAtRuntime(group: Group): Boolean = group == Group.Runtime || group == Group.TestOnly

// A class needed at runtime may refer to: classes of its own group or of a group that is kept at least as long (a
// runtime class may not need a test-only one), the standard library, the declared dependencies of its module, and
// classes of the root package that are not listed, if these classes meet the same rules.
def referencesFromRuntimeClasses(classes: Map[String, PublishedClass]): List[String] = {
  def directProblem(from: PublishedClass, group: Group, referenced: String): Option[String] =
    if (isRuntimeDependency(from.module, referenced)) None
    else
      classes.get(referenced) match {
        case Some(published) =>
          groupOfClass(published) match {
            case Some(Group.Runtime)                             => None
            case Some(Group.TestOnly) if group == Group.TestOnly => None
            case Some(Group.TestOnly)        => Some(s"used at runtime only in tests (module ${published.module})")
            case Some(Group.CompileTimeOnly) => Some(s"used only during macro expansion (module ${published.module})")
            case None if isInRootPackage(referenced) => None // checked by `unavailableNeeds`
            case None                                => Some(s"not in the tables (module ${published.module})")
          }
        case None if isHearthClass(referenced)       => Some("not a class of a published module")
        case None if isInStandardLibrary(referenced) => None
        case None => Some("neither in the standard library nor in a runtime dependency of the module")
      }

  def isUnlistedRootClass(name: String): Boolean =
    isInRootPackage(name) && classes.get(name).exists(groupOfClass(_).isEmpty)

  // Classes that an unlisted class of the root package needs, directly or through other unlisted classes, but which
  // are not available at runtime.
  val unavailableNeedsCache = scala.collection.mutable.Map.empty[(String, Group), List[String]]
  def unavailableNeeds(rootClass: String, group: Group): List[String] =
    unavailableNeedsCache.getOrElseUpdate(
      (rootClass, group), {
        val visited = scala.collection.mutable.Set(rootClass)
        val queue = scala.collection.mutable.Queue(rootClass)
        val needs = List.newBuilder[String]
        while (queue.nonEmpty) {
          val cls = classes(queue.dequeue())
          referencedClasses(cls.file).foreach { referenced =>
            if (isUnlistedRootClass(referenced)) {
              if (visited.add(referenced)) queue.enqueue(referenced)
            } else if (directProblem(cls, group, referenced).isDefined) needs += referenced
          }
        }
        // Classes used only during macro expansion first: they are the more likely reason.
        needs.result().distinct.sortBy(name => (groupOf(packageOfInternalName(name)).contains(Group.TestOnly), name))
      }
    )

  def describe(name: String): String = name.replace('/', '.')

  val violations = for {
    cls <- classes.values.toList.sortBy(_.internalName)
    group <- groupOfClass(cls).filter(isNeededAtRuntime).toList
    referenced <- referencedClasses(cls.file).toList.sorted
    if referenced != cls.internalName
    reason <- directProblem(cls, group, referenced).orElse {
      Option.when(isUnlistedRootClass(referenced))(unavailableNeeds(referenced, group)).filter(_.nonEmpty).map {
        needs =>
          val examples = needs.take(3).map(describe).mkString(", ")
          val more = if (needs.size > 3) s" and ${needs.size - 3} more" else ""
          s"not listed as needed at runtime in the root package, and it needs $examples$more"
      }
    }.toList
  } yield s"${describe(cls.internalName)} -> ${describe(referenced)} ($reason)"
  violations.distinct
}

def valuesAfter(flag: String, args: List[String]): List[String] = args
  .sliding(2)
  .collect { case List(`flag`, value) => value }
  .toList

@main def checkRuntimePackages(args: String*): Unit = {
  val testClassDirs = directoriesAfter("--test-classes", args.toList)
  val ownClassDirs = directoriesAfter("--own-classes", args.toList)
  val publishedTargets = valuesAfter("--published-target", args.toList)
  val missingDirs = (testClassDirs ++ ownClassDirs).filterNot(Files.isDirectory(_))
  if (missingDirs.nonEmpty) {
    System.err.println(s"Not a directory: ${missingDirs.mkString(", ")} - compile the tests first")
    sys.exit(1)
  }
  val publishedClasses = publishedTargets.map(target => target -> publishedClassesIn(target))
  val missingPublishedDirs = publishedClasses.flatMap(_._2.left.toOption.toList.flatten)
  if (missingPublishedDirs.nonEmpty) {
    System.err.println(
      s"Not a directory: ${missingPublishedDirs.mkString(", ")} - compile the published modules first"
    )
    sys.exit(1)
  }

  val updateTheTables = s"Update the tables in the section '$sectionHeading' of $faqFile"
  val moveTheCode =
    "Code needed at runtime must not need code used only during macro expansion: move the macro code to a " +
      "compile-time package (or the class to a runtime package, and update the tables in " +
      s"'$sectionHeading' of $faqFile)"
  val problems = List(
    (
      "Packages of published modules that the FAQ does not classify as runtime / test-only / compile-time-only",
      unclassified,
      updateTheTables
    ),
    ("Packages listed in the FAQ that no published module contains", stale, updateTheTables),
    ("Published modules that the FAQ does not mention", unmentionedModules, updateTheTables),
    (
      "Classes that code expanded by macros refers to, but that the FAQ does not list as needed at runtime",
      referencesToCompileTimePackages(testClassDirs, ownClassDirs),
      updateTheTables
    )
  ) ++ publishedClasses.collect { case (target, Right(classes)) =>
    (
      s"Classes that classes needed at runtime ($target) refer to, but that are not available at runtime",
      referencesFromRuntimeClasses(classes),
      moveTheCode
    )
  }

  val found = problems.filter(_._2.nonEmpty)
  if (found.isEmpty) {
    println(
      s"All ${allPackages.size} packages of ${publishedModules.size} published modules are classified in $faqFile"
    )
    if (testClassDirs.nonEmpty)
      println(s"Classes in ${testClassDirs.mkString(", ")} refer only to packages needed at runtime")
    publishedTargets.foreach { target =>
      println(s"Classes of published modules needed at runtime ($target) refer only to classes available at runtime")
    }
  } else {
    found.foreach { case (title, entries, _) =>
      System.err.println(s"$title:")
      entries.foreach(entry => System.err.println(s"  - $entry"))
    }
    found.map(_._3).distinct.foreach(System.err.println)
    sys.exit(1)
  }
}

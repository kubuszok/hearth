//> using scala 3.3.9
//> using jvm 17

// Checks that the Scala 3 Cross-Quotes compiler plugin links against a given Scala 3 compiler.
//
// The plugin is compiled once, against the oldest supported compiler, and runs inside every newer one. A compiler that
// removes or changes the JVM signature of a method the plugin calls makes the plugin crash with a NoSuchMethodError
// (or a NoClassDefFoundError) in users' builds, so every method, field and class of the compiler and its libraries that
// the plugin refers to is looked up in that compiler's JARs, as the JVM would look it up: in the class and its
// superclasses and superinterfaces.
//
// Some references cannot be found even in the compiler the plugin is compiled against (e.g. members that the Scala
// compiler emits against a subclass, while the JVM finds them in a trait's static forwarder), so the same check runs
// against a baseline compiler first, and only references that the baseline has, but the checked compiler does not, are
// reported.
//
// Usage (from the repository root, after `sbt --client "hearthCrossQuotes/compile"`):
//
//   scala-cli run scripts/check-cross-quotes-plugin-linkage.scala -- \
//     --plugin hearth-cross-quotes/target/jvm-3/classes \
//     --scala 3.11.0-RC1-bin-20261231-d6777ff-NIGHTLY
//
// `--plugin` is a directory of class files or a JAR; `--scala` can be repeated; `--baseline` (default: 3.3.9, the
// compiler the plugin is compiled against) changes the baseline. Compilers are fetched with the `cs` launcher (Coursier),
// from Maven Central and the Scala nightlies repository.

import java.io.{ByteArrayInputStream, DataInputStream, InputStream}
import java.nio.file.{Files, Path, Paths}
import java.util.zip.ZipFile
import scala.jdk.CollectionConverters.*
import scala.sys.process.*

val defaultBaseline = "3.3.9"
val repositories = List("central", "https://repo.scala-lang.org/artifactory/maven-nightlies")
// The plugin's own classes are not looked up in the compiler.
val ownPackagePrefix = "hearth/"

sealed abstract class Kind(val label: String)
object Kind {
  case object Class extends Kind("class")
  case object Field extends Kind("field")
  case object Method extends Kind("method")
}
final case class Reference(kind: Kind, owner: String, name: String, descriptor: String) {
  override def toString: String = kind match {
    case Kind.Class => s"class  ${owner.replace('/', '.')}"
    case _          => s"${kind.label.padTo(6, ' ')} ${owner.replace('/', '.')}.$name$descriptor"
  }
}

final case class ClassInfo(
    superName: Option[String],
    interfaces: List[String],
    fields: Set[(String, String)],
    methods: Set[(String, String)]
)

// Class files

def readConstantPool(in: DataInputStream): Array[Any] = {
  val count = in.readUnsignedShort()
  val pool = Array.ofDim[Any](count)
  var index = 1
  while (index < count) {
    in.readUnsignedByte() match {
      case 1                => pool(index) = in.readUTF()
      case 7                => pool(index) = ("class", in.readUnsignedShort())
      case 9                => pool(index) = ("field", in.readUnsignedShort(), in.readUnsignedShort())
      case 10 | 11          => pool(index) = ("method", in.readUnsignedShort(), in.readUnsignedShort())
      case 12               => pool(index) = ("nameAndType", in.readUnsignedShort(), in.readUnsignedShort())
      case 8 | 16 | 19 | 20 => in.skipBytes(2)
      case 15               => in.skipBytes(3)
      case 3 | 4 | 17 | 18  => in.skipBytes(4)
      case 5 | 6            => in.skipBytes(8); index += 1 // longs and doubles take two slots
      case tag              => throw new IllegalStateException(s"Unknown constant pool tag $tag")
    }
    index += 1
  }
  pool
}

def className(pool: Array[Any], index: Int): String = pool(index) match {
  case ("class", nameIndex: Int) => pool(nameIndex).asInstanceOf[String]
  case other                     => throw new IllegalStateException(s"Not a class entry: $other")
}

def references(bytes: Array[Byte]): Set[Reference] = {
  val in = new DataInputStream(new ByteArrayInputStream(bytes))
  in.skipBytes(8) // magic, minor and major version
  val pool = readConstantPool(in)
  def member(kind: Kind, classIndex: Int, nameAndTypeIndex: Int): Reference = pool(nameAndTypeIndex) match {
    case ("nameAndType", nameIndex: Int, descriptorIndex: Int) =>
      Reference(
        kind,
        className(pool, classIndex),
        pool(nameIndex).asInstanceOf[String],
        pool(descriptorIndex).asInstanceOf[String]
      )
    case other => throw new IllegalStateException(s"Not a name and type entry: $other")
  }
  pool.iterator.collect {
    case ("class", nameIndex: Int) => Reference(Kind.Class, pool(nameIndex).asInstanceOf[String], "", "")
    case ("field", classIndex: Int, nameAndTypeIndex: Int)  => member(Kind.Field, classIndex, nameAndTypeIndex)
    case ("method", classIndex: Int, nameAndTypeIndex: Int) => member(Kind.Method, classIndex, nameAndTypeIndex)
  }.toSet
}

def classInfo(bytes: Array[Byte]): ClassInfo = {
  val in = new DataInputStream(new ByteArrayInputStream(bytes))
  in.skipBytes(8)
  val pool = readConstantPool(in)
  in.skipBytes(2) // access flags
  in.skipBytes(2) // this class
  val superIndex = in.readUnsignedShort()
  val interfaces = List.fill(in.readUnsignedShort())(className(pool, in.readUnsignedShort()))
  def readMembers(): Set[(String, String)] = List
    .fill(in.readUnsignedShort()) {
      in.skipBytes(2) // access flags
      val name = pool(in.readUnsignedShort()).asInstanceOf[String]
      val descriptor = pool(in.readUnsignedShort()).asInstanceOf[String]
      (0 until in.readUnsignedShort()).foreach { _ =>
        in.skipBytes(2)
        in.skipBytes(in.readInt())
      }
      name -> descriptor
    }
    .toSet
  val fields = readMembers()
  val methods = readMembers()
  ClassInfo(Option.when(superIndex != 0)(className(pool, superIndex)), interfaces, fields, methods)
}

def readAll(in: InputStream): Array[Byte] = try in.readAllBytes()
finally in.close()

def pluginClassFiles(plugin: Path): List[Array[Byte]] =
  if (Files.isDirectory(plugin))
    Files.walk(plugin).iterator.asScala.filter(_.toString.endsWith(".class")).map(Files.readAllBytes).toList
  else {
    val zip = new ZipFile(plugin.toFile)
    try zip.entries.asScala.filter(_.getName.endsWith(".class")).map(e => readAll(zip.getInputStream(e))).toList
    finally zip.close()
  }

// Compiler classpath

final class Classpath(jars: List[Path]) {
  private val zips = jars.map(jar => new ZipFile(jar.toFile))
  private val cache = scala.collection.mutable.Map.empty[String, Option[ClassInfo]]

  def find(name: String): Option[ClassInfo] = cache.getOrElseUpdate(
    name, {
      val entry = s"$name.class"
      zips.iterator
        .flatMap(zip => Option(zip.getEntry(entry)).map(e => readAll(zip.getInputStream(e))))
        .nextOption()
        .orElse(Option(ClassLoader.getPlatformClassLoader.getResourceAsStream(entry)).map(readAll))
        .map(classInfo)
    }
  )

  // The class, its superclasses and all their superinterfaces: where the JVM resolves fields and methods.
  def hierarchy(name: String): Iterator[ClassInfo] = {
    val seen = scala.collection.mutable.Set.empty[String]
    def loop(names: List[String]): Iterator[ClassInfo] = names.iterator.flatMap { n =>
      if (!seen.add(n)) Iterator.empty
      else find(n).iterator.flatMap(info => Iterator(info) ++ loop(info.superName.toList ++ info.interfaces))
    }
    loop(List(name))
  }

  def has(reference: Reference): Boolean = reference.kind match {
    case Kind.Class => find(reference.owner).isDefined
    case Kind.Field => hierarchy(reference.owner).exists(_.fields(reference.name -> reference.descriptor))
    case Kind.Method if reference.name == "<init>" =>
      find(reference.owner).exists(_.methods(reference.name -> reference.descriptor))
    case Kind.Method => hierarchy(reference.owner).exists(_.methods(reference.name -> reference.descriptor))
  }
}

def compilerClasspath(scalaVersion: String): List[Path] = {
  val repositoryArgs = repositories.flatMap(r => List("-r", r))
  val command =
    List("cs", "fetch") ++ repositoryArgs ++ List("--classpath", s"org.scala-lang:scala3-compiler_3:$scalaVersion")
  command.!!.trim.split(java.io.File.pathSeparator).toList.map(Paths.get(_))
}

def missingReferences(refs: Set[Reference], scalaVersion: String): Set[Reference] = {
  val classpath = new Classpath(compilerClasspath(scalaVersion))
  refs.filterNot(classpath.has)
}

def valuesAfter(flag: String, args: List[String]): List[String] = args
  .sliding(2)
  .collect { case List(`flag`, value) => value }
  .toList

@main def checkCrossQuotesPluginLinkage(args: String*): Unit = {
  val arguments = args.toList
  val plugin = valuesAfter("--plugin", arguments).headOption.map(Paths.get(_)).getOrElse {
    Console.err.println("Pass --plugin <directory with the plugin's classes or its JAR>")
    sys.exit(2)
  }
  val baseline = valuesAfter("--baseline", arguments).headOption.getOrElse(defaultBaseline)
  val checked = valuesAfter("--scala", arguments)
  if (checked.isEmpty) {
    Console.err.println("Pass at least one --scala <compiler version>")
    sys.exit(2)
  }

  val refs = pluginClassFiles(plugin)
    .flatMap(references)
    .filterNot(ref => ref.owner.startsWith(ownPackagePrefix) || ref.owner.startsWith("["))
    .toSet
  println(s"The plugin refers to ${refs.size} classes, fields and methods outside of it")

  val missingInBaseline = missingReferences(refs, baseline)
  println(s"Scala $baseline (baseline): ${missingInBaseline.size} of them not found, ignored in other compilers")

  val failures = checked.filter { scalaVersion =>
    val missing = (missingReferences(refs, scalaVersion) -- missingInBaseline).toList.sortBy(_.toString)
    if (missing.isEmpty) println(s"Scala $scalaVersion: OK")
    else {
      println(s"Scala $scalaVersion: ${missing.size} references not found (the plugin would crash on them):")
      missing.foreach(ref => println(s"  $ref"))
    }
    missing.nonEmpty
  }
  if (failures.nonEmpty) {
    println(s"The Cross-Quotes plugin does not link against Scala ${failures.mkString(", ")}")
    sys.exit(1)
  }
}

import sbt.*
import sbt.Keys.*

import java.util.zip.ZipFile
import scala.jdk.CollectionConverters.*
import scala.sys.process.*

/** Checks that an application which depends on hearth-runtime, and on hearth-compiletime only at compile time, ships
  * and runs without any compile-time class.
  */
object RuntimeOnlyAppCheck {

  val checkRuntimeOnlyApp = taskKey[Unit](
    "Builds the application with only its runtime classpath and checks that no compile-time class gets into it"
  )

  // scala-reflect, scala-compiler and scala3-compiler, which no application should need at runtime. Not the whole
  // `scala/reflect/macros/`: scala-library has the annotation that marks macro definitions there.
  private val compilerPackages = List(
    "scala/reflect/api/",
    "scala/reflect/internal/",
    "scala/reflect/runtime/",
    "scala/reflect/macros/blackbox/",
    "scala/reflect/macros/whitebox/",
    "scala/reflect/macros/contexts/",
    "scala/tools/",
    "dotty/tools/",
    "scala/quoted/runtime/impl/"
  )

  // Classes that are in the fat JAR, but must never be loaded: the proxies of hearth-runtime's macros, and the macro
  // APIs of the standard libraries.
  private val classesNeverLoaded = List("hearth.internal.", "scala.quoted.", "scala.reflect.macros.", "dotty.tools.")

  /** Classpath entries that are on the compile classpath, but not on the runtime one (`Provided` dependencies). */
  def compileOnlyEntries: Def.Initialize[Task[Seq[File]]] = Def.task {
    val runtime = (Runtime / dependencyClasspath).value.files.toSet
    val compileOnly = (Compile / dependencyClasspath).value.files.filterNot(runtime)
    if (!compileOnly.exists(_.getPath.replace('\\', '/').contains("/hearth-compiletime/")))
      sys.error(s"hearth-compiletime should be on the compile classpath only, compile-only entries: $compileOnly")
    compileOnly
  }

  private def entriesOf(file: File): Seq[String] =
    if (file.isDirectory) (file ** "*").get.filter(_.isFile).flatMap(IO.relativize(file, _)).map(_.replace('\\', '/'))
    else if (file.getName.endsWith(".jar")) {
      val zip = new ZipFile(file)
      try zip.entries().asScala.map(_.getName).toList
      finally zip.close()
    } else Nil

  /** The JVM check: the fat JAR has no class of a compile-only dependency and no compiler class, and running it loads
    * none of the classes that only macros use.
    */
  def checkFatJar(fatJar: File, compileOnly: Seq[File], log: Logger): Unit = {
    val compileOnlyClasses = compileOnly.flatMap(entriesOf).filter(_.endsWith(".class")).toSet
    val entries = entriesOf(fatJar)
    val leaked = entries.filter { entry =>
      compileOnlyClasses(entry) || compilerPackages.exists(entry.startsWith) || entry.startsWith("META-INF/services/hearth.")
    }
    if (leaked.nonEmpty)
      sys.error(s"$fatJar contains compile-time classes:\n${leaked.sorted.take(50).mkString("\n")}")
    log.info(s"$fatJar: ${entries.size} entries, none of them from the compile-only dependencies or the compiler")

    val java = file(sys.props("java.home")) / "bin" / "java"
    val output = new StringBuilder
    val exitCode = Process(Seq(java.getPath, "-verbose:class", "-jar", fatJar.getPath))
      .!(ProcessLogger(line => output.append(line).append('\n'), line => output.append(line).append('\n')))
    val lines = output.toString.split('\n').toList
    val loadedClass = """(?:\[class,load\] |\[Loaded )([\w.$]+)""".r.unanchored
    val loaded = lines.collect { case loadedClass(name) => name }
    val appOutput = lines.filterNot(line => line.contains("[class,load]") || line.startsWith("[Loaded "))
    if (exitCode != 0 || !appOutput.exists(_.contains("hearth-runtime-only application: OK")))
      sys.error(s"java -jar $fatJar failed (exit code $exitCode):\n${appOutput.mkString("\n")}")
    val forbidden = loaded.filter(name => classesNeverLoaded.exists(name.startsWith))
    if (forbidden.nonEmpty) sys.error(s"java -jar $fatJar loaded classes used only by macros:\n${forbidden.mkString("\n")}")
    if (!loaded.exists(_.startsWith("hearth.typename.")))
      sys.error(s"java -jar $fatJar did not load hearth.typename classes, so -verbose:class output was not parsed")
    log.info(s"java -jar $fatJar ran with ${loaded.size} classes loaded, none of them used only by macros")
  }

  /** The Scala.js and Scala Native check: the linkers get only the runtime classpath. */
  def checkLinkerClasspath(linkerClasspath: Seq[File], compileOnly: Seq[File]): Unit = {
    val leaked = linkerClasspath.filter(compileOnly.toSet)
    if (leaked.nonEmpty) sys.error(s"The linker classpath contains compile-only dependencies: ${leaked.mkString(", ")}")
  }
}

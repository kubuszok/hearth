package hearth

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/** Compiles code with the compiler, plugins and classpath of `hearth-tests`, in a separate JVM, and returns what the
  * compiler printed.
  *
  * `compileErrors` type-checks the code only, so it cannot show errors of macro annotations or of the Cross-Quotes
  * phases that run after the typer.
  */
object NegCompiler {

  private lazy val properties: java.util.Properties = {
    val loaded = new java.util.Properties
    val in = getClass.getClassLoader.getResourceAsStream("hearth-neg-compiler.properties")
    try loaded.load(in)
    finally in.close()
    loaded
  }

  /** Whether the code is compiled by Scala 3. */
  lazy val isScala3: Boolean = properties.getProperty("scala3").toBoolean

  /** The options that enable macro annotations on Scala 2 (none are needed on Scala 3). */
  lazy val macroAnnotations: Seq[String] = if (isScala3) Nil else Seq("-Ymacro-annotations")

  /** Compiles `sources` (file name -> content) with `extraOptions` and returns the compiler's output. */
  def compile(sources: (String, String)*)(extraOptions: String*): String =
    run(sources, extraOptions, keepCrossQuotes = true, keepOnClasspath = _ => true)

  /** Like [[compile]], without the Cross-Quotes compiler plugin (only Scala 3 has one). */
  def compileWithoutCrossQuotesPlugin(sources: (String, String)*)(extraOptions: String*): String =
    run(sources, extraOptions, keepCrossQuotes = false, keepOnClasspath = _ => true)

  /** Like [[compile]], with only the classpath entries for which `keepOnClasspath` holds. */
  def compileWithClasspathEntries(keepOnClasspath: String => Boolean)(sources: (String, String)*)(
      extraOptions: String*
  ): String =
    run(sources, extraOptions, keepCrossQuotes = true, keepOnClasspath = keepOnClasspath)

  /** Whether the compilation printed no errors. */
  def succeeded(output: String): Boolean = !output.toLowerCase.contains("error")

  /** A source file of a trait mixed into `MacroCommons`, with `body` inside it. */
  def inMacroCommons(body: String): String =
    s"""package negtest
       |
       |import hearth.*
       |
       |trait Logic { this: MacroCommons =>
       |$body
       |}
       |""".stripMargin

  private def run(
      sources: Seq[(String, String)],
      extraOptions: Seq[String],
      keepCrossQuotes: Boolean,
      keepOnClasspath: String => Boolean
  ): String = {
    val dir = Files.createTempDirectory("hearth-neg-compiler")
    val out = Files.createDirectory(dir.resolve("out"))
    val files: Seq[Path] = sources.map { case (name, content) =>
      Files.write(dir.resolve(name), content.getBytes(StandardCharsets.UTF_8))
    }
    val options = properties
      .getProperty("options")
      .split("\n")
      .toSeq
      .filter(_.nonEmpty)
      .filter(option => keepCrossQuotes || !(option.contains("hearth-cross-quotes") || option.startsWith("-P:hearth")))
    val java = Path.of(System.getProperty("java.home"), "bin", "java").toString
    val command =
      Seq(java, "-Xss8m", "-cp", properties.getProperty("compilerClasspath"), properties.getProperty("main")) ++
        Seq("-classpath", classpath(keepOnClasspath), "-d", out.toString) ++ options ++ extraOptions ++
        files.map(_.toString)
    val process = new ProcessBuilder(command*).redirectErrorStream(true).start()
    val output = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    process.waitFor()
    output
  }

  private def classpath(keepOnClasspath: String => Boolean): String =
    properties
      .getProperty("classpath")
      .split(java.io.File.pathSeparator)
      .filter(keepOnClasspath)
      .mkString(java.io.File.pathSeparator)
}

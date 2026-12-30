package hearth

import hearth.NegCompiler.{compileWithClasspathEntries, succeeded}

/** hearth-runtime's macros are implemented in hearth-compiletime, which it finds with `ServiceLoader` during the
  * expansion, so a build that forgot hearth-compiletime has to get an explanation rather than a missing class.
  */
final class RuntimeWithoutCompiletimeSpec extends MacroSuite {

  private val usesRuntimeMacros =
    "Usage.scala" ->
      """package runtimeonly
        |
        |object Usage {
        |  val typeName: hearth.typename.TypeName[List[Int]] = hearth.typename.TypeName.derived[List[Int]]
        |  val line: hearth.source.Line = hearth.source.Line.derived
        |  val jdk: hearth.JDKVersion = hearth.JDKVersion.compiletimeJDKVersion
        |}
        |""".stripMargin

  private def isCompileTimeModule(entry: String): Boolean =
    entry.replace('\\', '/').contains("/hearth-compiletime/")

  group("hearth-runtime's macros") {

    test("expand when hearth-compiletime is on the compile classpath") {
      val output = compileWithClasspathEntries(_ => true)(usesRuntimeMacros)()
      assert(succeeded(output), output)
    }

    test("explain which artifact to add when hearth-compiletime is not on the compile classpath") {
      compileWithClasspathEntries(entry => !isCompileTimeModule(entry))(usesRuntimeMacros)().check(
        "The macros of hearth.typename.TypeName are implemented in hearth-compiletime, which is not on the compile classpath.",
        "The macros of hearth.source are implemented in hearth-compiletime, which is not on the compile classpath.",
        "The macros of hearth.JDKVersion and hearth.ScalaVersion are implemented in hearth-compiletime, which is not on the compile classpath.",
        "\"com.kubuszok\" %% \"hearth-compiletime\" % \"<hearth version>\" % Provided"
      )
    }
  }
}

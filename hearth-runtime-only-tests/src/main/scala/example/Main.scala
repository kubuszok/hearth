package example

import hearth.{JDKVersion, LanguageVersion, ScalaVersion}
import hearth.data.Data
import hearth.source.{FileName, Line, Location, Text}
import hearth.typename.TypeName

final case class Person(name: String, age: Int)

/** An application that uses every runtime utility of Hearth whose instances macros create, built with hearth-runtime as
  * its only Hearth dependency at runtime (hearth-compiletime is `Provided`).
  */
object Main {

  private def nameOf[A](implicit typeName: TypeName[A]): String = typeName.simplePrint

  private def locationOf(implicit location: Location): Location = location

  private def check(description: String, actual: Any, expected: Any): Unit =
    if (actual != expected) throw new AssertionError(s"$description: expected $expected, got $actual")

  def main(args: Array[String]): Unit = {
    check("derived TypeName", TypeName.derived[Person].plainPrint, "example.Person")
    check("TypeName found by implicit search", nameOf[List[Option[Person]]], "List[Option[Person]]")

    val line: Line = Line.derived
    check("Line", line > 0, true)
    check("FileName", (FileName.derived: String), "Main.scala")
    check("Location", locationOf.fileName: String, "Main.scala")

    val text: Text[Int] = Text.generate(1 + 2)
    check("Text", (text.value, text.source), (3, "1 + 2"))

    val compileTimeScala: ScalaVersion = ScalaVersion.byCompileTime
    check("ScalaVersion.byCompileTime", compileTimeScala.toLanguageVersion, LanguageVersion.byHearth)
    val compileTimeJdk: JDKVersion = JDKVersion.compiletimeJDKVersion
    check("JDKVersion.compiletimeJDKVersion", compileTimeJdk.minor >= 8, true)

    check("Data", Data.map("age" -> Data(42)).render, "{\n  age: 42\n}")

    println("hearth-runtime-only application: OK")
  }
}

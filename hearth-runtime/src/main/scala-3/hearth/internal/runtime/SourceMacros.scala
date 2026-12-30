package hearth
package internal
package runtime

import source.{File, FileName, Line, MethodName, Text}

import scala.quoted.*

/** The macros of `hearth.source`, implemented in hearth-compiletime - not meant to be used directly. */
trait SourceMacros {

  def methodName: Expr[MethodName]
  def line: Expr[Line]
  def file: Expr[File]
  def fileName: Expr[FileName]
  def text[T: Type](value: Expr[T]): Expr[Text[T]]
}

/** Registered by hearth-compiletime as a `java.util.ServiceLoader` service. */
trait SourceMacrosFactory {

  def apply(q: Quotes): SourceMacros
}

/** What the givens of `hearth.source` splice: loads [[SourceMacros]] once per macro class loader - not meant to be
  * called directly.
  */
object SourceMacrosProxy {

  private val macrosOf = "hearth.source"

  private lazy val factory: Either[String, SourceMacrosFactory] =
    MacroImplementationLoader.load(macrosOf)(
      java.util.ServiceLoader.load(classOf[SourceMacrosFactory], classOf[SourceMacrosFactory].getClassLoader)
    )

  private def macros(using q: Quotes): SourceMacros =
    MacroImplementationLoader.instantiate(factory, macrosOf)(_(q)).fold(q.reflect.report.errorAndAbort(_), identity)

  def methodName(using Quotes): Expr[MethodName] = macros.methodName
  def line(using Quotes): Expr[Line] = macros.line
  def file(using Quotes): Expr[File] = macros.file
  def fileName(using Quotes): Expr[FileName] = macros.fileName
  def text[T: Type](value: Expr[T])(using Quotes): Expr[Text[T]] = macros.text[T](value)
}

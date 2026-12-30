package hearth
package internal
package runtime

import source.{File, FileName, Line, MethodName, Text}

import scala.reflect.macros.blackbox

/** The macros of `hearth.source`, implemented in hearth-compiletime - not meant to be used directly. */
trait SourceMacros {

  val c: blackbox.Context

  def methodName: c.Expr[MethodName]
  def line: c.Expr[Line]
  def file: c.Expr[File]
  def fileName: c.Expr[FileName]
  def text[T: c.WeakTypeTag](value: c.Expr[T]): c.Expr[Text[T]]
}

/** Registered by hearth-compiletime as a `java.util.ServiceLoader` service. */
trait SourceMacrosFactory {

  def apply(c0: blackbox.Context): SourceMacros { val c: c0.type }
}

/** The bundle that the implicits of `hearth.source` point to: forwards to [[SourceMacros]], loaded once per macro class
  * loader.
  */
final private[hearth] class SourceMacrosBundle(val c: blackbox.Context) {

  private def macros: SourceMacros { val c: SourceMacrosBundle.this.c.type } =
    MacroImplementationLoader
      .instantiate(SourceMacrosBundle.factory, SourceMacrosBundle.macrosOf)(_(c))
      .fold(c.abort(c.enclosingPosition, _), identity)

  def methodName: c.Expr[MethodName] = macros.methodName
  def line: c.Expr[Line] = macros.line
  def file: c.Expr[File] = macros.file
  def fileName: c.Expr[FileName] = macros.fileName
  def text[T: c.WeakTypeTag](value: c.Expr[T]): c.Expr[Text[T]] = macros.text[T](value)
}
private[hearth] object SourceMacrosBundle {

  private val macrosOf = "hearth.source"

  private lazy val factory: Either[String, SourceMacrosFactory] =
    MacroImplementationLoader.load(macrosOf)(
      java.util.ServiceLoader.load(classOf[SourceMacrosFactory], classOf[SourceMacrosFactory].getClassLoader)
    )
}

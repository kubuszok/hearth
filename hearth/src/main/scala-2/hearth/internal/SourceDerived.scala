package hearth
package internal

import source.{File, FileName, Line, MethodName, Text}

import scala.reflect.macros.blackbox

final private[hearth] class SourceDerived(val c: blackbox.Context) extends MacroCommonsScala2 with SourceMacros {

  def methodNameImpl: c.Expr[MethodName] = methodName
  def lineImpl: c.Expr[Line] = line
  def fileImpl: c.Expr[File] = file
  def fileNameImpl: c.Expr[FileName] = fileName
  def textImpl[T: c.WeakTypeTag](value: c.Expr[T]): c.Expr[Text[T]] = text[T](value)
}

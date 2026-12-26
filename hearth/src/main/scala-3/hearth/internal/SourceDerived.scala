package hearth
package internal

import source.{File, FileName, Line, MethodName, Text}

import scala.quoted.*

final private[internal] class SourceDerived(q: Quotes) extends MacroCommonsScala3(using q), SourceMacros

/** Macro implementations of the givens in `hearth.source` - not meant to be called directly. */
object SourceDerived {

  def methodNameImpl(using q: Quotes): Expr[MethodName] = new SourceDerived(q).methodName
  def lineImpl(using q: Quotes): Expr[Line] = new SourceDerived(q).line
  def fileImpl(using q: Quotes): Expr[File] = new SourceDerived(q).file
  def fileNameImpl(using q: Quotes): Expr[FileName] = new SourceDerived(q).fileName
  def textImpl[T: Type](value: Expr[T])(using q: Quotes): Expr[Text[T]] = new SourceDerived(q).text[T](value)
}

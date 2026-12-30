package hearth
package internal

import source.{File, FileName, Line, MethodName, Text}

private[hearth] trait SourceMacrosImpl { this: MacroCommons =>

  def methodName: Expr[MethodName] = {
    val method = currentMethod
    val name = Expr(method.name)
    Expr.quote(MethodName.wrap(Expr.splice(name)))
  }

  def line: Expr[Line] = {
    val lineNo = Expr(Environment.currentPosition.line)
    Expr.quote(Line.wrap(Expr.splice(lineNo)))
  }

  def file: Expr[File] = {
    val pathString = Expr(currentFile.toString().replace("\\", "/"))
    Expr.quote(File.wrap(Expr.splice(pathString)))
  }

  def fileName: Expr[FileName] = {
    val fileName = Expr(currentFile.getFileName.toString())
    Expr.quote(FileName.wrap(Expr.splice(fileName)))
  }

  def text[T: Type](value: Expr[T]): Expr[Text[T]] = {
    val source = Expr(value.sourceCode.map(_.trim).getOrElse(value.plainPrint))
    Expr.quote(Text(Expr.splice(value), Expr.splice(source)))
  }

  private def currentMethod: UntypedMethod = UntypedMethod.enclosing.getOrElse(
    Environment.reportErrorAndAbort(s"No method found for position ${Environment.currentPosition}")
  )

  private def currentFile: java.nio.file.Path = Environment.currentPosition.file.getOrElse(
    Environment.reportErrorAndAbort(s"No file found for position ${Environment.currentPosition}")
  )
}

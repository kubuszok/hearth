package hearth
package treeprinter

import scala.util.control.NonFatal

@CrossMacroBundle
trait ShowCodePrettyFixturesImpl { this: MacroCommons =>

  def testExprPrettyPrint[A: Type](expr: Expr[A]): Expr[String] =
    asExprOrError("Failed to pretty print expression")(expr.prettyPrint)

  def testExprPlainPrint[A: Type](expr: Expr[A]): Expr[String] =
    asExprOrError("Failed to plain print expression")(expr.plainPrint)

  def testExprPrettyAST[A: Type](expr: Expr[A]): Expr[String] =
    asExprOrError("Failed to pretty AST expression")(expr.prettyAST)

  def testExprPlainAST[A: Type](expr: Expr[A]): Expr[String] =
    asExprOrError("Failed to plain AST expression")(expr.plainAST)

  def testTypePrettyPrint[A: Type]: Expr[String] =
    asExprOrError("Failed to pretty print type")(Type[A].prettyPrint)

  def testTypePlainPrint[A: Type]: Expr[String] =
    asExprOrError("Failed to plain print type")(Type[A].plainPrint)

  private def asExprOrError(onError: String)(thunk: => String): Expr[String] = try
    Expr(thunk)
  catch {
    case NonFatal(e) =>
      val msg = e.getMessage()
      val stackTrace = e.getStackTrace
        .map(st => s"  ${st.getClassName}.${st.getMethodName} at ${st.getFileName}:${st.getLineNumber}")
        .mkString("\n")
      Environment.reportErrorAndAbort(s"$onError: $msg:\n$stackTrace")
  }
}

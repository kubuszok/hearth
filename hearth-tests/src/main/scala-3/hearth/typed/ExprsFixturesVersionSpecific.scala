package hearth
package typed

import hearth.data.Data

@CrossMacroBundle
private[typed] trait ExprsFixturesScala3Impl { this: MacroCommonsScala3 =>

  // A throwable escaping a macro is not reported as a failed expansion: e.g. on `NoClassDefFoundError` the compiler
  // assumes the macro needs a class compiled in the same run, suspends the compilation unit and fails to compile it
  // later ("already defined"). Catching it here lets a test show what escaped.
  def testSemiEvalThrowable[A: Type](expr: Expr[A]): Expr[Data] = {
    val thrown =
      try {
        val _ = expr.semiEval
        "<nothing>"
      } catch {
        case thrown @ (_: LinkageError | _: Exception) => thrown.getClass.getName
      }
    Expr(Data.map("thrown" -> Data(thrown)))
  }

  def testIArrayOneWayCodecs: Expr[Data] = {
    implicit val intType: Type[Int] = Type.of[Int]
    def oneWay[A: ExprCodec](value: A): Data = {
      val encoded = Expr(value)
      Data.map(
        "encoded" -> Data(encoded.plainPrint)
      )
    }
    Expr(
      Data.map(
        "IArray[Int]" -> oneWay(IArray[Int](1))
      )
    )
  }
}

trait ExprsFixturesVersionSpecific {

  @CrossMacro
  def testSemiEvalThrowable[A](expr: A): Data =
    CrossMacroBundle[ExprsFixturesScala3Impl](_.testSemiEvalThrowable[A](expr))

  @CrossMacro
  def testIArrayOneWayCodecs: Data = CrossMacroBundle[ExprsFixturesScala3Impl](_.testIArrayOneWayCodecs)
}

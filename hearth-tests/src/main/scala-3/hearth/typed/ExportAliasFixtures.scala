package hearth
package typed

import hearth.data.Data

import scala.quoted.*

@CrossMacroBundle
private[typed] trait ExportAliasFixtures { this: MacroCommonsScala3 =>

  def testSubtyping[A: Type, B: Type]: Expr[Data] = Expr(
    Data.map(
      "A <:< B" -> Data(Type[A] <:< Type[B]),
      "B <:< A" -> Data(Type[B] <:< Type[A]),
      "A =:= B" -> Data(Type[A] =:= Type[B])
    )
  )

  def testConstructWith[A: Type, Arg: Type](arg: Expr[Arg]): Expr[Data] =
    Type[A].primaryConstructor match {
      case None              => Expr(Data("no primary constructor"))
      case Some(constructor) =>
        constructor.fold(
          onInstance = _ => Environment.reportErrorAndAbort("a constructor needs no instance"),
          onTypes = _ => Map.empty,
          onValues = _.parameters.flatten.map { case (name, _) => name -> arg.as_?? }.toMap
        ) match {
          case Right(built) =>
            given Quotes = quotes
            val builtExpr = built.value.asInstanceOf[scala.quoted.Expr[Any]]
            '{ Data($builtExpr.toString) }
          case Left(error) => Expr(Data(s"LEFT: ${removeAnsiColors(error)}"))
        }
    }

  def testChildrenConformToParent[A: Type]: Expr[Data] =
    Type[A].directChildren match {
      case None           => Expr(Data("no direct children"))
      case Some(children) =>
        Expr(Data.map(children.toList.map { case (name, child) =>
          import child.Underlying as C
          name -> Data(Type[C] <:< Type[A])
        }*))
    }
}

object ExportAliasFixtures {
  @CrossMacro
  def testSubtyping[A, B]: Data = CrossMacroBundle[ExportAliasFixtures](_.testSubtyping[A, B])

  @CrossMacro
  def testConstructWith[A, Arg](arg: Arg): Data =
    CrossMacroBundle[ExportAliasFixtures](_.testConstructWith[A, Arg](arg))

  @CrossMacro
  def testChildrenConformToParent[A]: Data = CrossMacroBundle[ExportAliasFixtures](_.testChildrenConformToParent[A])

}

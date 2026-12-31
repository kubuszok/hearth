package hearth
package typed

import hearth.data.Data

import scala.deriving.Mirror
import scala.quoted.*

@CrossMacroBundle
private[typed] trait EnumCaseChildrenFixtures { this: MacroCommonsScala3 =>

  def testEnumCaseChildren[A: Type]: Expr[Data] =
    Expr(Data.map(Type[A].directChildren.toList.flatMap(_.toList).map { case (name, child) =>
      import child.Underlying as C
      name -> describe[C]
    }*))

  def testEnumCase[A: Type]: Expr[Data] = Expr(describe[A])

  def testEnumCaseChildrenAnnotations[A: Type]: Expr[Data] =
    Expr(Data.map(Type[A].directChildren.toList.flatMap(_.toList).map { case (name, child) =>
      import child.Underlying as C
      name -> annotationsOf[C]
    }*))

  def testEnumCaseAnnotations[A: Type]: Expr[Data] = Expr(annotationsOf[A])

  private def annotationsOf[C: Type]: Data = Data.list(Type.annotations[C].map(ann => Data(ann.plainPrint))*)

  // The implicits the compiler resolves for a type are what derivations built on `directChildren` rely on.
  private def describe[C: Type]: Data = {
    given Quotes = quotes
    import quotes.reflect.*
    val mirror = scala.quoted.Expr.summon[Mirror.Of[C]].map(_.asTerm.tpe) match {
      case Some(m) if m <:< TypeRepr.of[Mirror.Singleton] => "Mirror.Singleton"
      case Some(m) if m <:< TypeRepr.of[Mirror.Sum]       => "Mirror.Sum"
      case Some(_)                                        => "other Mirror"
      case None                                           => "no Mirror.Of"
    }
    Data.map(
      "Mirror.Of" -> Data(mirror),
      "ValueOf found" -> Data(scala.quoted.Expr.summon[ValueOf[C]].isDefined),
      "isSealed" -> Data(Type[C].isSealed),
      "isCaseClass" -> Data(Type[C].isCaseClass),
      "isCaseVal" -> Data(Type[C].isCaseVal)
    )
  }
}

object EnumCaseChildrenFixtures {
  @CrossMacro
  def testEnumCaseChildren[A]: Data = CrossMacroBundle[EnumCaseChildrenFixtures](_.testEnumCaseChildren[A])

  @CrossMacro
  def testEnumCase[A]: Data = CrossMacroBundle[EnumCaseChildrenFixtures](_.testEnumCase[A])

  @CrossMacro
  def testEnumCaseChildrenAnnotations[A]: Data =
    CrossMacroBundle[EnumCaseChildrenFixtures](_.testEnumCaseChildrenAnnotations[A])

  @CrossMacro
  def testEnumCaseAnnotations[A]: Data = CrossMacroBundle[EnumCaseChildrenFixtures](_.testEnumCaseAnnotations[A])

}

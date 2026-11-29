package hearth
package crossquotes

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

object ConstantAliasExamples {
  type Witness1[A] = Any
  type Witness2[A, B] = Any
  type WitnessK1[F[_]] = Any
}

// `Type.CtorN.of` written directly in a macro bundle class - not in a trait self-typed as `MacroCommons` - where
// `Type[A]` is known to be `c.WeakTypeTag[A]`.
final private class CtorOfConstantAliasFixtures(val c: blackbox.Context) extends MacroCommonsScala2 {

  def testConstantAliasCtorsImpl: c.Expr[Data] = {
    val witness1 = Type.Ctor1.of[ConstantAliasExamples.Witness1]
    val witness2 = Type.Ctor2.of[ConstantAliasExamples.Witness2]
    val witnessK1 = Type.CtorK1.of[ConstantAliasExamples.WitnessK1]
    implicit val list: Type.Ctor1[List] = Type.Ctor1.of[List]
    Expr(
      Data.map(
        "Ctor1" -> Data(witness1.apply[Int].plainPrint),
        "Ctor2" -> Data(witness2.apply[Int, String].plainPrint),
        "CtorK1" -> Data(witnessK1.apply[List].plainPrint)
      )
    )
  }
}

object CtorOfConstantAliasFixtures {

  def testConstantAliasCtors: Data = macro CtorOfConstantAliasFixtures.testConstantAliasCtorsImpl
}

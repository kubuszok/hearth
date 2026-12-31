package hearth
package typed

import hearth.data.Data

object ExprCodecFixtures {

  @CrossMacro
  def testExprCodecRoundTrip[A](expr: A): Data =
    CrossMacroBundle[ExprCodecFixturesImpl](_.testExprCodecRoundTrip[A](expr))

  @CrossMacro
  def testSemiQuoteReLift[A](expr: A): Data = CrossMacroBundle[ExprCodecFixturesImpl](_.testSemiQuoteReLift[A](expr))

  @CrossMacro
  def testSemiQuotePrimitives: Data = CrossMacroBundle[ExprCodecFixturesImpl](_.testSemiQuotePrimitives)

  @CrossMacro
  def testSemiQuoteCaseClass: Data = CrossMacroBundle[ExprCodecFixturesImpl](_.testSemiQuoteCaseClass)

  @CrossMacro
  def testSemiQuoteSealedChild: Data = CrossMacroBundle[ExprCodecFixturesImpl](_.testSemiQuoteSealedChild)

  @CrossMacro
  def testSemiQuoteSingleton: Data = CrossMacroBundle[ExprCodecFixturesImpl](_.testSemiQuoteSingleton)

  @CrossMacro
  def testSemiQuoteWithOverride: Data = CrossMacroBundle[ExprCodecFixturesImpl](_.testSemiQuoteWithOverride)

  @CrossMacro
  def testSemiQuoteFailure: Data = CrossMacroBundle[ExprCodecFixturesImpl](_.testSemiQuoteFailure)

  @CrossMacro
  def testBuiltInCodecExprTypes: Data = CrossMacroBundle[ExprCodecFixturesImpl](_.testBuiltInCodecExprTypes)

  @CrossMacro
  def testDeriveToExprFailure: Data = CrossMacroBundle[ExprCodecFixturesImpl](_.testDeriveToExprFailure)

  @CrossMacro
  def testDeriveFromExprFailure(expr: hearth.examples.expr_codecs.NotQuotable): Data =
    CrossMacroBundle[ExprCodecFixturesImpl](_.testDeriveFromExprFailure(expr))

  @CrossMacro
  def testOverrideMapReuseForRepeatedFieldType: Data =
    CrossMacroBundle[ExprCodecFixturesImpl](_.testOverrideMapReuseForRepeatedFieldType)
}

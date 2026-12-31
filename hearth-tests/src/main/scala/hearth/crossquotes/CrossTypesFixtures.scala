package hearth
package crossquotes

import hearth.data.Data

object CrossTypesFixtures {

  @CrossMacro
  def testTypeOf[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeOf[A])

  @CrossMacro
  def testTypeCtor1[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor1[A])

  @CrossMacro
  def testTypeCtorLiteralPreservation: Data =
    CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtorLiteralPreservation)

  @CrossMacro
  def testTypeCtor2[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor2[A])

  @CrossMacro
  def testTypeCtor3[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor3[A])

  @CrossMacro
  def testTypeCtor4[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor4[A])

  @CrossMacro
  def testTypeCtor5[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor5[A])

  @CrossMacro
  def testTypeCtor6[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor6[A])

  @CrossMacro
  def testTypeCtor7[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor7[A])

  @CrossMacro
  def testTypeCtor8[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor8[A])

  @CrossMacro
  def testTypeCtor9[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor9[A])

  @CrossMacro
  def testTypeCtor10[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor10[A])

  @CrossMacro
  def testTypeCtor11[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor11[A])

  @CrossMacro
  def testTypeCtor12[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor12[A])

  @CrossMacro
  def testTypeCtor13[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor13[A])

  @CrossMacro
  def testTypeCtor14[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor14[A])

  @CrossMacro
  def testTypeCtor15[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor15[A])

  @CrossMacro
  def testTypeCtor16[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor16[A])

  @CrossMacro
  def testTypeCtor17[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor17[A])

  @CrossMacro
  def testTypeCtor18[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor18[A])

  @CrossMacro
  def testTypeCtor19[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor19[A])

  @CrossMacro
  def testTypeCtor20[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor20[A])

  @CrossMacro
  def testTypeCtor21[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor21[A])

  @CrossMacro
  def testTypeCtor22[A]: Data = CrossMacroBundle[CrossTypesFixturesImpl](_.testTypeCtor22[A])
}

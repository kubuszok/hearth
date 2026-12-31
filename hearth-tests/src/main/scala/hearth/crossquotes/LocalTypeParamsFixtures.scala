package hearth
package crossquotes

object LocalTypeParamsFixtures {

  @CrossMacro
  def testEnumWithLocalParams[F[_]]: hearth.fp.Functor[F] =
    CrossMacroBundle[CrossCtorInjectionFixturesImpl](_.testEnumWithLocalParams[F])

  @CrossMacro
  def testTraverseWithLocalParams[F[_]]: hearth.fp.Traverse[F] =
    CrossMacroBundle[CrossCtorInjectionFixturesImpl](_.testTraverseWithLocalParams[F])

  @CrossMacro
  def testHigherKindedLocalParam: data.Data =
    CrossMacroBundle[CrossCtorInjectionFixturesImpl](_.testHigherKindedLocalParam)

  @CrossMacro
  def testLocalParamAsArgument: data.Data = CrossMacroBundle[CrossCtorInjectionFixturesImpl](_.testLocalParamAsArgument)
}

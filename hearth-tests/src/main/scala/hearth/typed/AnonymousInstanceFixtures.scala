package hearth
package typed

import hearth.data.Data

object AnonymousInstanceFixtures {

  @CrossMacro
  def testAnonymousInstanceParse[A]: Data =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceParse[A])

  @CrossMacro
  def testAnonymousInstanceParseWithMixins[A, M1]: Data =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceParseWithMixinsOf[A, M1])

  @CrossMacro
  def testAnonymousInstanceConstruct[A]: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstruct[A])

  @CrossMacro
  def testAnonymousInstanceConstructWithMixins[A, M1]: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstructWithMixinsOf[A, M1])

  @CrossMacro
  def testAnonymousInstanceConstructWithCtorIndex[A](ctorIndex: Int): String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstructWithCtorIndex[A](ctorIndex))

  @CrossMacro
  def testAnonymousInstanceParseInaccessible: Data =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceParseInaccessible)

  @CrossMacro
  def testAnonymousInstanceConstructNoOverrides[A]: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstructNoOverrides[A])

  @CrossMacro
  def testAnonymousInstanceConstructNoOverridesWithMixins[A, M1]: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstructNoOverridesWithMixinsOf[A, M1])

  @CrossMacro
  def testAnonymousInstanceConstructOverridingFinal[A](finalMethodName: String): String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstructOverridingFinal[A](finalMethodName))

  @CrossMacro
  def testAnonymousInstanceCapturedOverride(captured: String): String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceCapturedOverride(captured))

  @CrossMacro
  def testAnonymousInstanceConstructNamingReturnTypes[A]: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstructNamingReturnTypes[A])

  @CrossMacro
  def testAnonymousInstanceOverrideParameterTypes: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceOverrideParameterTypes)

  @CrossMacro
  def testAnonymousInstanceOverrideUsingParams(captured: String): String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceOverrideUsingParams(captured))

  @CrossMacro
  def testAnonymousInstanceOverrideReferencingQuoteParam: String => String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceOverrideReferencingQuoteParam)

  @CrossMacro
  def testAnonymousInstanceValDefBodyInSplice: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceValDefBodyInSplice)

  @CrossMacro
  def testAnonymousInstanceTwoValDefInstancesInSplice: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceTwoValDefInstancesInSplice)

  @CrossMacro
  def testAnonymousInstanceConstructOverloads: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstructOverloads)

  @CrossMacro
  def testAnonymousInstanceConstructGeneric: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstructGeneric)

  @CrossMacro
  def testAnonymousInstanceConstructGenericConcreteReturn: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstructGenericConcreteReturn)

  @CrossMacro
  def testAnonymousInstanceConstructGenericFactory: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstructGenericFactory)

  @CrossMacro
  def testAnonymousInstanceConstructSymbolic: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstructSymbolic)

  @CrossMacro
  def testAnonymousInstanceConstructImplicitParam: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstructImplicitParam)

  @CrossMacro
  def testAnonymousInstanceConstructAbstractVal: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstructAbstractVal)

  @CrossMacro
  def testAnonymousInstanceConstructThisType: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstructThisType)

  @CrossMacro
  def testAnonymousInstanceClassifiedMethodsWithMixins[A, M1]: Data =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceClassifiedMethodsWithMixinsOf[A, M1])

  @CrossMacro
  def testAnonymousInstanceConstructWithoutConstructor[A]: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstructWithoutConstructor[A])

  @CrossMacro
  def testAnonymousInstanceConstructByName: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstructByName)

  @CrossMacro
  def testAnonymousInstanceConstructVar: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceConstructVar)

  @CrossMacro
  def testAnonymousInstanceForwardTo[A](source: A): A =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceForwardTo[A](source))

  @CrossMacro
  def testAnonymousInstanceForwardedTypes[A](source: A): Data =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceForwardedTypes[A](source))

  @CrossMacro
  def testAnonymousInstanceForwardCastingInQuote: hearth.examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering[
    Option
  ] => hearth.examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering[Option] =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceForwardCastingInQuote)

  @CrossMacro
  def testAnonymousInstanceTypeMembers[A]: Data =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceTypeMembers[A])

  @CrossMacro
  def testAnonymousInstanceRefinedTypeMemberThroughAlias: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceRefinedTypeMemberThroughAlias)

  @CrossMacro
  def testAnonymousInstanceRefinedTypeMemberInline: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceRefinedTypeMemberInline)

  @CrossMacro
  def testAnonymousInstanceBoundedTypeMember: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceBoundedTypeMember)

  @CrossMacro
  def testAnonymousInstanceRefinedTypeConstructorMember: String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceRefinedTypeConstructorMember)

  @CrossMacro
  def testAnonymousInstanceTypeMemberFromSource: hearth.examples.anonymous_instances.AlgWithTypeMember[List] => String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceTypeMemberFromSource)

  @CrossMacro
  def testAnonymousInstanceTypeConstructorMemberFromSource
      : hearth.examples.anonymous_instances.AlgWithAbstractTypeClass[List] => String =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceTypeConstructorMemberFromSource)

  @CrossMacro
  def testAnonymousInstanceOverriddenParameters[A]: Data =
    CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceOverriddenParameters[A])

  @CrossMacro
  def testAnonymousInstanceAliasTypeConstructor: hearth.examples.anonymous_instances.AlgWithTypeMember[
    hearth.examples.anonymous_instances.ErasedWitness.W
  ] => String = CrossMacroBundle[AnonymousInstanceFixturesImpl](_.testAnonymousInstanceAliasTypeConstructor)
}

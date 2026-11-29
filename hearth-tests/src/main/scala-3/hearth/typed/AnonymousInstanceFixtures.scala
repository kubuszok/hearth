package hearth
package typed

import hearth.data.Data

import scala.quoted.*

final private class AnonymousInstanceFixtures(q: Quotes)
    extends MacroCommonsScala3(using q),
      AnonymousInstanceFixturesImpl

object AnonymousInstanceFixtures {

  inline def testAnonymousInstanceParse[A]: Data = ${ testAnonymousInstanceParseImpl[A] }
  private def testAnonymousInstanceParseImpl[A: Type](using q: Quotes): Expr[Data] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceParse[A]

  inline def testAnonymousInstanceParseWithMixins[A, M1]: Data = ${
    testAnonymousInstanceParseWithMixinsImpl[A, M1]
  }
  private def testAnonymousInstanceParseWithMixinsImpl[A: Type, M1: Type](using q: Quotes): Expr[Data] = {
    val mc = new AnonymousInstanceFixtures(q)
    mc.testAnonymousInstanceParseWithMixins[A](mc.UntypedType.fromTyped[M1].as_??)
  }

  inline def testAnonymousInstanceConstruct[A]: String = ${ testAnonymousInstanceConstructImpl[A] }
  private def testAnonymousInstanceConstructImpl[A: Type](using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceConstruct[A]

  inline def testAnonymousInstanceConstructWithMixins[A, M1]: String = ${
    testAnonymousInstanceConstructWithMixinsImpl[A, M1]
  }
  private def testAnonymousInstanceConstructWithMixinsImpl[A: Type, M1: Type](using q: Quotes): Expr[String] = {
    val mc = new AnonymousInstanceFixtures(q)
    mc.testAnonymousInstanceConstructWithMixins[A](mc.UntypedType.fromTyped[M1].as_??)
  }

  inline def testAnonymousInstanceConstructWithCtorIndex[A](inline ctorIndex: Int): String = ${
    testAnonymousInstanceConstructWithCtorIndexImpl[A]('ctorIndex)
  }
  private def testAnonymousInstanceConstructWithCtorIndexImpl[A: Type](
      ctorIndex: Expr[Int]
  )(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceConstructWithCtorIndex[A](ctorIndex)

  inline def testAnonymousInstanceParseInaccessible: Data = ${ testAnonymousInstanceParseInaccessibleImpl }
  private def testAnonymousInstanceParseInaccessibleImpl(using q: Quotes): Expr[Data] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceParseInaccessible

  inline def testAnonymousInstanceConstructNoOverrides[A]: String = ${
    testAnonymousInstanceConstructNoOverridesImpl[A]
  }
  private def testAnonymousInstanceConstructNoOverridesImpl[A: Type](using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceConstructNoOverrides[A]

  inline def testAnonymousInstanceConstructNoOverridesWithMixins[A, M1]: String = ${
    testAnonymousInstanceConstructNoOverridesWithMixinsImpl[A, M1]
  }
  private def testAnonymousInstanceConstructNoOverridesWithMixinsImpl[A: Type, M1: Type](using
      q: Quotes
  ): Expr[String] = {
    val mc = new AnonymousInstanceFixtures(q)
    mc.testAnonymousInstanceConstructNoOverridesWithMixins[A](mc.UntypedType.fromTyped[M1].as_??)
  }

  inline def testAnonymousInstanceConstructOverridingFinal[A](inline finalMethodName: String): String = ${
    testAnonymousInstanceConstructOverridingFinalImpl[A]('finalMethodName)
  }
  private def testAnonymousInstanceConstructOverridingFinalImpl[A: Type](
      finalMethodName: Expr[String]
  )(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceConstructOverridingFinal[A](finalMethodName)

  inline def testAnonymousInstanceCapturedOverride(inline captured: String): String = ${
    testAnonymousInstanceCapturedOverrideImpl('captured)
  }
  private def testAnonymousInstanceCapturedOverrideImpl(captured: Expr[String])(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceCapturedOverride(captured)

  inline def testAnonymousInstanceConstructNamingReturnTypes[A]: String = ${
    testAnonymousInstanceConstructNamingReturnTypesImpl[A]
  }
  private def testAnonymousInstanceConstructNamingReturnTypesImpl[A: Type](using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceConstructNamingReturnTypes[A]

  inline def testAnonymousInstanceOverrideParameterTypes: String = ${ testAnonymousInstanceOverrideParameterTypesImpl }
  private def testAnonymousInstanceOverrideParameterTypesImpl(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceOverrideParameterTypes

  inline def testAnonymousInstanceOverrideUsingParams(inline captured: String): String = ${
    testAnonymousInstanceOverrideUsingParamsImpl('captured)
  }
  private def testAnonymousInstanceOverrideUsingParamsImpl(captured: Expr[String])(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceOverrideUsingParams(captured)

  inline def testAnonymousInstanceOverrideReferencingQuoteParam: String => String = ${
    testAnonymousInstanceOverrideReferencingQuoteParamImpl
  }
  private def testAnonymousInstanceOverrideReferencingQuoteParamImpl(using q: Quotes): Expr[String => String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceOverrideReferencingQuoteParam

  inline def testAnonymousInstanceValDefBodyInSplice: String = ${ testAnonymousInstanceValDefBodyInSpliceImpl }
  private def testAnonymousInstanceValDefBodyInSpliceImpl(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceValDefBodyInSplice

  inline def testAnonymousInstanceTwoValDefInstancesInSplice: String = ${
    testAnonymousInstanceTwoValDefInstancesInSpliceImpl
  }
  private def testAnonymousInstanceTwoValDefInstancesInSpliceImpl(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceTwoValDefInstancesInSplice

  inline def testAnonymousInstanceConstructOverloads: String = ${ testAnonymousInstanceConstructOverloadsImpl }
  private def testAnonymousInstanceConstructOverloadsImpl(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceConstructOverloads

  inline def testAnonymousInstanceConstructGeneric: String = ${ testAnonymousInstanceConstructGenericImpl }
  private def testAnonymousInstanceConstructGenericImpl(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceConstructGeneric

  inline def testAnonymousInstanceConstructGenericConcreteReturn: String = ${
    testAnonymousInstanceConstructGenericConcreteReturnImpl
  }
  private def testAnonymousInstanceConstructGenericConcreteReturnImpl(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceConstructGenericConcreteReturn

  inline def testAnonymousInstanceConstructGenericFactory: String = ${
    testAnonymousInstanceConstructGenericFactoryImpl
  }
  private def testAnonymousInstanceConstructGenericFactoryImpl(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceConstructGenericFactory

  inline def testAnonymousInstanceConstructSymbolic: String = ${ testAnonymousInstanceConstructSymbolicImpl }
  private def testAnonymousInstanceConstructSymbolicImpl(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceConstructSymbolic

  inline def testAnonymousInstanceConstructImplicitParam: String = ${ testAnonymousInstanceConstructImplicitParamImpl }
  private def testAnonymousInstanceConstructImplicitParamImpl(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceConstructImplicitParam

  inline def testAnonymousInstanceConstructAbstractVal: String = ${ testAnonymousInstanceConstructAbstractValImpl }
  private def testAnonymousInstanceConstructAbstractValImpl(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceConstructAbstractVal

  inline def testAnonymousInstanceConstructThisType: String = ${ testAnonymousInstanceConstructThisTypeImpl }
  private def testAnonymousInstanceConstructThisTypeImpl(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceConstructThisType

  inline def testAnonymousInstanceClassifiedMethodsWithMixins[A, M1]: Data = ${
    testAnonymousInstanceClassifiedMethodsWithMixinsImpl[A, M1]
  }
  private def testAnonymousInstanceClassifiedMethodsWithMixinsImpl[A: Type, M1: Type](using q: Quotes): Expr[Data] = {
    val mc = new AnonymousInstanceFixtures(q)
    mc.testAnonymousInstanceClassifiedMethodsWithMixins[A](mc.UntypedType.fromTyped[M1].as_??)
  }

  inline def testAnonymousInstanceConstructWithoutConstructor[A]: String = ${
    testAnonymousInstanceConstructWithoutConstructorImpl[A]
  }
  private def testAnonymousInstanceConstructWithoutConstructorImpl[A: Type](using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceConstructWithoutConstructor[A]

  inline def testAnonymousInstanceConstructByName: String = ${ testAnonymousInstanceConstructByNameImpl }
  private def testAnonymousInstanceConstructByNameImpl(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceConstructByName

  inline def testAnonymousInstanceConstructVar: String = ${ testAnonymousInstanceConstructVarImpl }
  private def testAnonymousInstanceConstructVarImpl(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceConstructVar

  inline def testAnonymousInstanceForwardTo[A](source: A): A = ${ testAnonymousInstanceForwardToImpl[A]('source) }
  private def testAnonymousInstanceForwardToImpl[A: Type](source: Expr[A])(using q: Quotes): Expr[A] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceForwardTo[A](source)

  inline def testAnonymousInstanceForwardedTypes[A](source: A): Data = ${
    testAnonymousInstanceForwardedTypesImpl[A]('source)
  }
  private def testAnonymousInstanceForwardedTypesImpl[A: Type](source: Expr[A])(using q: Quotes): Expr[Data] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceForwardedTypes[A](source)

  inline def testAnonymousInstanceForwardCastingInQuote
      : hearth.examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering[
        Option
      ] => hearth.examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering[Option] = ${
    testAnonymousInstanceForwardCastingInQuoteImpl
  }
  private def testAnonymousInstanceForwardCastingInQuoteImpl(using
      q: Quotes
  ): Expr[
    hearth.examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering[
      Option
    ] => hearth.examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering[Option]
  ] = new AnonymousInstanceFixtures(q).testAnonymousInstanceForwardCastingInQuote

  inline def testAnonymousInstanceTypeMembers[A]: Data = ${ testAnonymousInstanceTypeMembersImpl[A] }
  private def testAnonymousInstanceTypeMembersImpl[A: Type](using q: Quotes): Expr[Data] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceTypeMembers[A]

  inline def testAnonymousInstanceRefinedTypeMemberThroughAlias: String = ${
    testAnonymousInstanceRefinedTypeMemberThroughAliasImpl
  }
  private def testAnonymousInstanceRefinedTypeMemberThroughAliasImpl(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceRefinedTypeMemberThroughAlias

  inline def testAnonymousInstanceRefinedTypeMemberInline: String = ${
    testAnonymousInstanceRefinedTypeMemberInlineImpl
  }
  private def testAnonymousInstanceRefinedTypeMemberInlineImpl(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceRefinedTypeMemberInline

  inline def testAnonymousInstanceBoundedTypeMember: String = ${ testAnonymousInstanceBoundedTypeMemberImpl }
  private def testAnonymousInstanceBoundedTypeMemberImpl(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceBoundedTypeMember

  inline def testAnonymousInstanceRefinedTypeConstructorMember: String = ${
    testAnonymousInstanceRefinedTypeConstructorMemberImpl
  }
  private def testAnonymousInstanceRefinedTypeConstructorMemberImpl(using q: Quotes): Expr[String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceRefinedTypeConstructorMember

  inline def testAnonymousInstanceTypeMemberFromSource
      : hearth.examples.anonymous_instances.AlgWithTypeMember[List] => String = ${
    testAnonymousInstanceTypeMemberFromSourceImpl
  }
  private def testAnonymousInstanceTypeMemberFromSourceImpl(using
      q: Quotes
  ): Expr[hearth.examples.anonymous_instances.AlgWithTypeMember[List] => String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceTypeMemberFromSource

  inline def testAnonymousInstanceTypeConstructorMemberFromSource
      : hearth.examples.anonymous_instances.AlgWithAbstractTypeClass[List] => String = ${
    testAnonymousInstanceTypeConstructorMemberFromSourceImpl
  }
  private def testAnonymousInstanceTypeConstructorMemberFromSourceImpl(using
      q: Quotes
  ): Expr[hearth.examples.anonymous_instances.AlgWithAbstractTypeClass[List] => String] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceTypeConstructorMemberFromSource

  inline def testAnonymousInstanceOverriddenParameters[A]: Data = ${
    testAnonymousInstanceOverriddenParametersImpl[A]
  }
  private def testAnonymousInstanceOverriddenParametersImpl[A: Type](using q: Quotes): Expr[Data] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceOverriddenParameters[A]

  inline def testAnonymousInstanceAliasTypeConstructor: hearth.examples.anonymous_instances.AlgWithTypeMember[
    hearth.examples.anonymous_instances.ErasedWitness.W
  ] => String = ${ testAnonymousInstanceAliasTypeConstructorImpl }
  private def testAnonymousInstanceAliasTypeConstructorImpl(using
      q: Quotes
  ): Expr[
    hearth.examples.anonymous_instances.AlgWithTypeMember[hearth.examples.anonymous_instances.ErasedWitness.W] => String
  ] =
    new AnonymousInstanceFixtures(q).testAnonymousInstanceAliasTypeConstructor
}

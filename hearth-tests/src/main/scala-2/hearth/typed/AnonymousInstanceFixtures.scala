package hearth
package typed

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class AnonymousInstanceFixtures(val c: blackbox.Context)
    extends MacroCommonsScala2
    with AnonymousInstanceFixturesImpl {

  def testAnonymousInstanceParseImpl[A: c.WeakTypeTag]: c.Expr[Data] = testAnonymousInstanceParse[A]

  def testAnonymousInstanceParseWithMixinsImpl[A: c.WeakTypeTag, M1: c.WeakTypeTag]: c.Expr[Data] =
    testAnonymousInstanceParseWithMixins[A](Type.of[M1].as_??)

  def testAnonymousInstanceConstructImpl[A: c.WeakTypeTag]: c.Expr[String] = testAnonymousInstanceConstruct[A]

  def testAnonymousInstanceConstructWithMixinsImpl[A: c.WeakTypeTag, M1: c.WeakTypeTag]: c.Expr[String] =
    testAnonymousInstanceConstructWithMixins[A](Type.of[M1].as_??)

  def testAnonymousInstanceConstructWithCtorIndexImpl[A: c.WeakTypeTag](
      ctorIndex: c.Expr[Int]
  ): c.Expr[String] =
    testAnonymousInstanceConstructWithCtorIndex[A](ctorIndex)

  def testAnonymousInstanceParseInaccessibleImpl: c.Expr[Data] = testAnonymousInstanceParseInaccessible

  def testAnonymousInstanceConstructNoOverridesImpl[A: c.WeakTypeTag]: c.Expr[String] =
    testAnonymousInstanceConstructNoOverrides[A]

  def testAnonymousInstanceConstructNoOverridesWithMixinsImpl[A: c.WeakTypeTag, M1: c.WeakTypeTag]: c.Expr[String] =
    testAnonymousInstanceConstructNoOverridesWithMixins[A](Type.of[M1].as_??)

  def testAnonymousInstanceConstructOverridingFinalImpl[A: c.WeakTypeTag](
      finalMethodName: c.Expr[String]
  ): c.Expr[String] =
    testAnonymousInstanceConstructOverridingFinal[A](finalMethodName)

  def testAnonymousInstanceCapturedOverrideImpl(captured: c.Expr[String]): c.Expr[String] =
    testAnonymousInstanceCapturedOverride(captured)

  def testAnonymousInstanceOverrideParameterTypesImpl: c.Expr[String] = testAnonymousInstanceOverrideParameterTypes

  def testAnonymousInstanceConstructNamingReturnTypesImpl[A: c.WeakTypeTag]: c.Expr[String] =
    testAnonymousInstanceConstructNamingReturnTypes[A]

  def testAnonymousInstanceOverrideUsingParamsImpl(captured: c.Expr[String]): c.Expr[String] =
    testAnonymousInstanceOverrideUsingParams(captured)

  def testAnonymousInstanceOverrideReferencingQuoteParamImpl: c.Expr[String => String] =
    testAnonymousInstanceOverrideReferencingQuoteParam

  def testAnonymousInstanceValDefBodyInSpliceImpl: c.Expr[String] = testAnonymousInstanceValDefBodyInSplice

  def testAnonymousInstanceTwoValDefInstancesInSpliceImpl: c.Expr[String] =
    testAnonymousInstanceTwoValDefInstancesInSplice

  def testAnonymousInstanceConstructOverloadsImpl: c.Expr[String] = testAnonymousInstanceConstructOverloads

  def testAnonymousInstanceConstructGenericImpl: c.Expr[String] = testAnonymousInstanceConstructGeneric

  def testAnonymousInstanceConstructGenericConcreteReturnImpl: c.Expr[String] =
    testAnonymousInstanceConstructGenericConcreteReturn

  def testAnonymousInstanceConstructGenericFactoryImpl: c.Expr[String] =
    testAnonymousInstanceConstructGenericFactory

  def testAnonymousInstanceConstructSymbolicImpl: c.Expr[String] = testAnonymousInstanceConstructSymbolic

  def testAnonymousInstanceConstructImplicitParamImpl: c.Expr[String] = testAnonymousInstanceConstructImplicitParam

  def testAnonymousInstanceConstructAbstractValImpl: c.Expr[String] = testAnonymousInstanceConstructAbstractVal

  def testAnonymousInstanceConstructThisTypeImpl: c.Expr[String] = testAnonymousInstanceConstructThisType

  def testAnonymousInstanceClassifiedMethodsWithMixinsImpl[A: c.WeakTypeTag, M1: c.WeakTypeTag]: c.Expr[Data] =
    testAnonymousInstanceClassifiedMethodsWithMixins[A](Type.of[M1].as_??)

  def testAnonymousInstanceConstructWithoutConstructorImpl[A: c.WeakTypeTag]: c.Expr[String] =
    testAnonymousInstanceConstructWithoutConstructor[A]

  def testAnonymousInstanceConstructByNameImpl: c.Expr[String] = testAnonymousInstanceConstructByName

  def testAnonymousInstanceConstructVarImpl: c.Expr[String] = testAnonymousInstanceConstructVar

  def testAnonymousInstanceForwardToImpl[A: c.WeakTypeTag](source: c.Expr[A]): c.Expr[A] =
    testAnonymousInstanceForwardTo[A](source)

  def testAnonymousInstanceForwardedTypesImpl[A: c.WeakTypeTag](source: c.Expr[A]): c.Expr[Data] =
    testAnonymousInstanceForwardedTypes[A](source)

  def testAnonymousInstanceForwardCastingInQuoteImpl: c.Expr[
    hearth.examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering[
      Option
    ] => hearth.examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering[Option]
  ] = testAnonymousInstanceForwardCastingInQuote

  def testAnonymousInstanceTypeMembersImpl[A: c.WeakTypeTag]: c.Expr[Data] = testAnonymousInstanceTypeMembers[A]

  def testAnonymousInstanceRefinedTypeMemberThroughAliasImpl: c.Expr[String] =
    testAnonymousInstanceRefinedTypeMemberThroughAlias

  def testAnonymousInstanceRefinedTypeMemberInlineImpl: c.Expr[String] = testAnonymousInstanceRefinedTypeMemberInline

  def testAnonymousInstanceBoundedTypeMemberImpl: c.Expr[String] = testAnonymousInstanceBoundedTypeMember

  def testAnonymousInstanceRefinedTypeConstructorMemberImpl: c.Expr[String] =
    testAnonymousInstanceRefinedTypeConstructorMember

  def testAnonymousInstanceTypeMemberFromSourceImpl
      : c.Expr[hearth.examples.anonymous_instances.AlgWithTypeMember[List] => String] =
    testAnonymousInstanceTypeMemberFromSource

  def testAnonymousInstanceTypeConstructorMemberFromSourceImpl
      : c.Expr[hearth.examples.anonymous_instances.AlgWithAbstractTypeClass[List] => String] =
    testAnonymousInstanceTypeConstructorMemberFromSource

  def testAnonymousInstanceOverriddenParametersImpl[A: c.WeakTypeTag]: c.Expr[Data] =
    testAnonymousInstanceOverriddenParameters[A]

  def testAnonymousInstanceAliasTypeConstructorImpl: c.Expr[
    hearth.examples.anonymous_instances.AlgWithTypeMember[hearth.examples.anonymous_instances.ErasedWitness.W] => String
  ] = testAnonymousInstanceAliasTypeConstructor
}

object AnonymousInstanceFixtures {

  def testAnonymousInstanceParse[A]: Data = macro AnonymousInstanceFixtures.testAnonymousInstanceParseImpl[A]

  def testAnonymousInstanceParseWithMixins[A, M1]: Data =
    macro AnonymousInstanceFixtures.testAnonymousInstanceParseWithMixinsImpl[A, M1]

  def testAnonymousInstanceConstruct[A]: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructImpl[A]

  def testAnonymousInstanceConstructWithMixins[A, M1]: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructWithMixinsImpl[A, M1]

  def testAnonymousInstanceConstructWithCtorIndex[A](ctorIndex: Int): String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructWithCtorIndexImpl[A]

  def testAnonymousInstanceParseInaccessible: Data =
    macro AnonymousInstanceFixtures.testAnonymousInstanceParseInaccessibleImpl

  def testAnonymousInstanceConstructNoOverrides[A]: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructNoOverridesImpl[A]

  def testAnonymousInstanceConstructNoOverridesWithMixins[A, M1]: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructNoOverridesWithMixinsImpl[A, M1]

  def testAnonymousInstanceConstructOverridingFinal[A](finalMethodName: String): String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructOverridingFinalImpl[A]

  def testAnonymousInstanceCapturedOverride(captured: String): String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceCapturedOverrideImpl

  def testAnonymousInstanceConstructNamingReturnTypes[A]: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructNamingReturnTypesImpl[A]

  def testAnonymousInstanceOverrideParameterTypes: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceOverrideParameterTypesImpl

  def testAnonymousInstanceOverrideUsingParams(captured: String): String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceOverrideUsingParamsImpl

  def testAnonymousInstanceOverrideReferencingQuoteParam: String => String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceOverrideReferencingQuoteParamImpl

  def testAnonymousInstanceValDefBodyInSplice: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceValDefBodyInSpliceImpl

  def testAnonymousInstanceTwoValDefInstancesInSplice: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceTwoValDefInstancesInSpliceImpl

  def testAnonymousInstanceConstructOverloads: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructOverloadsImpl

  def testAnonymousInstanceConstructGeneric: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructGenericImpl

  def testAnonymousInstanceConstructGenericConcreteReturn: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructGenericConcreteReturnImpl

  def testAnonymousInstanceConstructGenericFactory: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructGenericFactoryImpl

  def testAnonymousInstanceConstructSymbolic: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructSymbolicImpl

  def testAnonymousInstanceConstructImplicitParam: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructImplicitParamImpl

  def testAnonymousInstanceConstructAbstractVal: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructAbstractValImpl

  def testAnonymousInstanceConstructThisType: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructThisTypeImpl

  def testAnonymousInstanceClassifiedMethodsWithMixins[A, M1]: Data =
    macro AnonymousInstanceFixtures.testAnonymousInstanceClassifiedMethodsWithMixinsImpl[A, M1]

  def testAnonymousInstanceConstructWithoutConstructor[A]: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructWithoutConstructorImpl[A]

  def testAnonymousInstanceConstructByName: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructByNameImpl

  def testAnonymousInstanceConstructVar: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceConstructVarImpl

  def testAnonymousInstanceForwardTo[A](source: A): A =
    macro AnonymousInstanceFixtures.testAnonymousInstanceForwardToImpl[A]

  def testAnonymousInstanceForwardedTypes[A](source: A): Data =
    macro AnonymousInstanceFixtures.testAnonymousInstanceForwardedTypesImpl[A]

  def testAnonymousInstanceForwardCastingInQuote: hearth.examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering[
    Option
  ] => hearth.examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering[Option] =
    macro AnonymousInstanceFixtures.testAnonymousInstanceForwardCastingInQuoteImpl

  def testAnonymousInstanceTypeMembers[A]: Data =
    macro AnonymousInstanceFixtures.testAnonymousInstanceTypeMembersImpl[A]

  def testAnonymousInstanceRefinedTypeMemberThroughAlias: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceRefinedTypeMemberThroughAliasImpl

  def testAnonymousInstanceRefinedTypeMemberInline: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceRefinedTypeMemberInlineImpl

  def testAnonymousInstanceBoundedTypeMember: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceBoundedTypeMemberImpl

  def testAnonymousInstanceRefinedTypeConstructorMember: String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceRefinedTypeConstructorMemberImpl

  def testAnonymousInstanceTypeMemberFromSource: hearth.examples.anonymous_instances.AlgWithTypeMember[List] => String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceTypeMemberFromSourceImpl

  def testAnonymousInstanceTypeConstructorMemberFromSource
      : hearth.examples.anonymous_instances.AlgWithAbstractTypeClass[List] => String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceTypeConstructorMemberFromSourceImpl

  def testAnonymousInstanceOverriddenParameters[A]: Data =
    macro AnonymousInstanceFixtures.testAnonymousInstanceOverriddenParametersImpl[A]

  def testAnonymousInstanceAliasTypeConstructor: hearth.examples.anonymous_instances.AlgWithTypeMember[
    hearth.examples.anonymous_instances.ErasedWitness.W
  ] => String =
    macro AnonymousInstanceFixtures.testAnonymousInstanceAliasTypeConstructorImpl
}

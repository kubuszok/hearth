package hearth
package typed

import hearth.data.Data

import scala.language.experimental.macros
import scala.reflect.macros.blackbox

final private class TypesFixtures(val c: blackbox.Context) extends MacroCommonsScala2 with TypesFixturesImpl {

  def testNamesPrintersImpl[A: c.WeakTypeTag]: c.Expr[Data] = testNamesPrinters[A]

  def testClassOfTypeImpl[A: c.WeakTypeTag]: c.Expr[Data] = testClassOfType[A]

  def testPositionImpl[A: c.WeakTypeTag]: c.Expr[Data] = testPosition[A]

  def testChildrenImpl[A: c.WeakTypeTag]: c.Expr[Data] = testChildren[A]

  def testAnnotationsImpl[A: c.WeakTypeTag]: c.Expr[Data] = testAnnotations[A]

  def testAnnotationTypeComparisonImpl[A: c.WeakTypeTag]: c.Expr[Data] = testAnnotationTypeComparison[A]

  def testAvailabilityImpl[A: c.WeakTypeTag]: c.Expr[Data] = testAvailability[A]

  def testMethodsAvailableAtCallSiteImpl[A: c.WeakTypeTag]: c.Expr[Data] = testMethodsAvailableAtCallSite[A]

  def testMethodVisibilitiesImpl[A: c.WeakTypeTag]: c.Expr[Data] = testMethodVisibilities[A]

  def testCaseFieldVisibilitiesImpl[A: c.WeakTypeTag]: c.Expr[Data] = testCaseFieldVisibilities[A]

  def testShortNameImpl[A: c.WeakTypeTag]: c.Expr[String] = testShortName[A]

  def testFlagsImpl[A: c.WeakTypeTag]: c.Expr[Data] = testFlags[A]
  def testTypeMembersImpl[A: c.WeakTypeTag]: c.Expr[Data] = testTypeMembers[A]
  def testSymbolFullNameImpl[A: c.WeakTypeTag]: c.Expr[String] = testSymbolFullName[A]
  def wildcardUpperBoundedBy[A: Type]: ?? =
    UntypedType.as_??(c.universe.internal.typeBounds(c.universe.definitions.NothingTpe, UntypedType.fromTyped[A]))
  def testKindFlagsOfWildcardImpl[A: c.WeakTypeTag]: c.Expr[Data] = testKindFlagsOfWildcard[A]
  def testKindFlagsOfTypeArgumentsImpl[A: c.WeakTypeTag]: c.Expr[Data] = testKindFlagsOfTypeArguments[A]
  def testIntersectionAndUnionMembersImpl[A: c.WeakTypeTag]: c.Expr[Data] = testIntersectionAndUnionMembers[A]
  def testIntersectionOfImpl[A: c.WeakTypeTag, B: c.WeakTypeTag, AAndB: c.WeakTypeTag]: c.Expr[Data] =
    testIntersectionOf[A, B, AAndB]
  def testUnionOfImpl[A: c.WeakTypeTag, B: c.WeakTypeTag, AOrB: c.WeakTypeTag]: c.Expr[Data] = testUnionOf[A, B, AOrB]
  def testPrefixObjectImpl[A: c.WeakTypeTag]: c.Expr[Data] = testPrefixObject[A]
  def testPrefixObjectClassNameImpl[A: c.WeakTypeTag]: c.Expr[String] = testPrefixObjectClassName[A]
  def testPrefixObjectEnumerationValuesImpl[A: c.WeakTypeTag]: c.Expr[List[String]] =
    testPrefixObjectEnumerationValues[A]
  def testJvmEnumImpl[A: c.WeakTypeTag]: c.Expr[Data] = testJvmEnum[A]

  def testChildrenNamesImpl[A: c.WeakTypeTag]: c.Expr[Data] = testChildrenNames[A]

  def testChildrenFlagsImpl[A: c.WeakTypeTag]: c.Expr[Data] = testChildrenFlags[A]

  def testComparisonsImpl[A: c.WeakTypeTag, B: c.WeakTypeTag]: c.Expr[Data] = testComparisons[A, B]

  def testTypeHierarchyImpl[A: c.WeakTypeTag, Parent: c.WeakTypeTag]: c.Expr[Data] = testTypeHierarchy[A, Parent]

  def testBidirectionalCodecsImpl: c.Expr[Data] = testBidirectionalCodecs

  def testNilAsCollectionCodecsImpl: c.Expr[Data] = testNilAsCollectionCodecs

  def testOneWayCodecsImpl: c.Expr[Data] = testOneWayCodecs

  def testUnionMembersImpl[A: c.WeakTypeTag]: c.Expr[Data] = testUnionMembers[A]

  def testOpaqueUnderlyingTypeImpl[A: c.WeakTypeTag]: c.Expr[Data] = testOpaqueUnderlyingType[A]

  def testTypeArgumentsImpl[A: c.WeakTypeTag]: c.Expr[Data] = testTypeArguments[A]

  def testIsProperTypeImpl[A: c.WeakTypeTag]: c.Expr[Data] = testIsProperType[A]

  def testDecompose1Impl[A: c.WeakTypeTag]: c.Expr[Data] = testDecompose1[A]

  def testDecompose2Impl[A: c.WeakTypeTag]: c.Expr[Data] = testDecompose2[A]

  def testMiniFunctorDerivationImpl[A: c.WeakTypeTag]: c.Expr[Data] = testMiniFunctorDerivation[A]

  def testDecomposeSummonNameImpl[A: c.WeakTypeTag]: c.Expr[String] = testDecomposeSummonName[A]

  def testCtorK1FromDiscoveredPartsImpl[A: c.WeakTypeTag]: c.Expr[Data] = testCtorK1FromDiscoveredParts[A]

  def testLambdaOverTypeConstructorImpl[A: c.WeakTypeTag, AppliedToOption: c.WeakTypeTag]: c.Expr[Data] =
    testLambdaOverTypeConstructor[A, AppliedToOption]

  def testLambdaOverProperTypeImpl[A: c.WeakTypeTag, AppliedToInt: c.WeakTypeTag]: c.Expr[Data] =
    testLambdaOverProperType[A, AppliedToInt]

  def testLambdaOverTwoTypesImpl[A: c.WeakTypeTag, AppliedToIntString: c.WeakTypeTag]: c.Expr[Data] =
    testLambdaOverTwoTypes[A, AppliedToIntString]

  def testLambdaOverInvalidParamsImpl: c.Expr[Data] = testLambdaOverInvalidParams

  def testTypeConstructorPrimitivesImpl[A: c.WeakTypeTag]: c.Expr[Data] = testTypeConstructorPrimitives[A]

  def testTypeConstructorPrimitivesOfExprImpl[A: c.WeakTypeTag](expr: c.Expr[A]): c.Expr[Data] =
    testTypeConstructorPrimitivesOfExpr[A](expr)

  def testDecomposesToImpl[A: c.WeakTypeTag, Expected: c.WeakTypeTag]: c.Expr[Data] = testDecomposesTo[A, Expected]

  def testSameTypeConstructorAndReapplyImpl[A: c.WeakTypeTag, B: c.WeakTypeTag]: c.Expr[Data] =
    testSameTypeConstructorAndReapply[A, B]

  def testFunctionTypeImpl[A: c.WeakTypeTag]: c.Expr[Data] = testFunctionType[A]

  def testPseudoCompanionObjectImpl[A: c.WeakTypeTag]: c.Expr[Data] = testPseudoCompanionObject[A]
  def testPseudoCompanionObjectValueImpl[A: c.WeakTypeTag]: c.Expr[Any] = testPseudoCompanionObjectValue[A]

  // As in derivation entry points: the macro's own type parameter comes with a `WeakTypeTag` of it APPLIED.
  def testCtor1OfOwnTypeParameterImpl[F[_]](implicit F: c.WeakTypeTag[F[Any]]): c.Expr[String] =
    testCtor1OfOwnTypeParameter[F](Type.Ctor1.of[F])
  def testCtor2OfOwnTypeParameterImpl[F[_, _]](implicit F: Type[F[Any, Any]]): c.Expr[String] =
    testCtor2OfOwnTypeParameter[F](Type.Ctor2.of[F])
  def testCtor1ArgumentOrderImpl[F[_], A: c.WeakTypeTag](implicit F: c.WeakTypeTag[F[Any]]): c.Expr[Data] =
    testCtor1ArgumentOrder[F, A](Type.Ctor1.of[F])
  def testCtor2ArgumentOrderImpl[F[_, _], A: c.WeakTypeTag](implicit F: c.WeakTypeTag[F[Any, Any]]): c.Expr[Data] =
    testCtor2ArgumentOrder[F, A](Type.Ctor2.of[F])
  def testCtor3ArgumentOrderImpl[F[_, _, _], A: c.WeakTypeTag](implicit
      F: c.WeakTypeTag[F[Any, Any, Any]]
  ): c.Expr[Data] =
    testCtor3ArgumentOrder[F, A](Type.Ctor3.of[F])
  def testReversed22ArgumentOrderImpl: c.Expr[Data] = testReversed22ArgumentOrder
  def testQuoteApplyingCtor1OfOwnTypeParameterImpl[F[_]](implicit F: c.WeakTypeTag[F[Any]]): c.Expr[String] =
    testQuoteApplyingCtor1OfOwnTypeParameter[F](Type.Ctor1.of[F])
  def testCtorK1OfOwnTypeParameterImpl[Alg[_[_]]](implicit Alg: c.WeakTypeTag[Alg[Option]]): c.Expr[String] =
    testCtorK1OfOwnTypeParameter[Alg](Type.CtorK1.of[Alg])
  def testQuoteApplyingCtorK1OfOwnTypeParameterImpl[Alg[_[_]]](implicit
      Alg: c.WeakTypeTag[Alg[Option]]
  ): c.Expr[String] =
    testQuoteApplyingCtorK1OfOwnTypeParameter[Alg](Type.CtorK1.of[Alg])
  def testQuoteWithCtorK1OfOwnTypeParameterImpl[Alg[_[_]]](implicit
      Alg: c.WeakTypeTag[Alg[Option]]
  ): c.Expr[String] =
    testQuoteWithCtorK1OfOwnTypeParameter[Alg](Type.CtorK1.of[Alg])

  def testLazyTypeScopeSafetyImpl: c.Expr[Data] = testLazyTypeScopeSafety
  def testBuiltInPredicatesImpl[A: c.WeakTypeTag]: c.Expr[Data] = testBuiltInPredicates[A]
  def testHierarchyListsImpl[A: c.WeakTypeTag]: c.Expr[Data] = testHierarchyLists[A]
  def testChildrenListImpl[A: c.WeakTypeTag]: c.Expr[Data] = testChildrenList[A]
  def testExhaustiveChildrenImpl[A: c.WeakTypeTag]: c.Expr[Data] = testExhaustiveChildren[A]
  def testCompanionObjectImpl[A: c.WeakTypeTag]: c.Expr[Data] = testCompanionObject[A]
  def testCompanionUnapplyCountImpl[A: c.WeakTypeTag]: c.Expr[Data] = testCompanionUnapplyCount[A]
  def testCompanionObjectValueImpl[A: c.WeakTypeTag]: c.Expr[Any] = testCompanionObjectValue[A]
  def testJavaBeanVisibilityImpl[A: c.WeakTypeTag]: c.Expr[Data] = testJavaBeanVisibility[A]
  def testTypeCacheAndLazyImpl: c.Expr[Data] = testTypeCacheAndLazy
  def testTypeCodecDecodingImpl: c.Expr[Data] = testTypeCodecDecoding
}

object TypesFixtures {

  def testNamesPrinters[A]: Data = macro TypesFixtures.testNamesPrintersImpl[A]

  def testClassOfType[A]: Data = macro TypesFixtures.testClassOfTypeImpl[A]

  def testPosition[A]: Data = macro TypesFixtures.testPositionImpl[A]

  def testChildren[A]: Data = macro TypesFixtures.testChildrenImpl[A]

  def testAnnotations[A]: Data = macro TypesFixtures.testAnnotationsImpl[A]

  def testAnnotationTypeComparison[A]: Data = macro TypesFixtures.testAnnotationTypeComparisonImpl[A]

  def testAvailability[A]: Data = macro TypesFixtures.testAvailabilityImpl[A]

  def testMethodsAvailableAtCallSite[A]: Data = macro TypesFixtures.testMethodsAvailableAtCallSiteImpl[A]

  def testMethodVisibilities[A]: Data = macro TypesFixtures.testMethodVisibilitiesImpl[A]

  def testCaseFieldVisibilities[A]: Data = macro TypesFixtures.testCaseFieldVisibilitiesImpl[A]

  def testShortName[A]: String = macro TypesFixtures.testShortNameImpl[A]

  def testFlags[A]: Data = macro TypesFixtures.testFlagsImpl[A]
  def testTypeMembers[A]: Data = macro TypesFixtures.testTypeMembersImpl[A]
  def testSymbolFullName[A]: String = macro TypesFixtures.testSymbolFullNameImpl[A]
  def testKindFlagsOfWildcard[A]: Data = macro TypesFixtures.testKindFlagsOfWildcardImpl[A]
  def testKindFlagsOfTypeArguments[A]: Data = macro TypesFixtures.testKindFlagsOfTypeArgumentsImpl[A]
  def testIntersectionAndUnionMembers[A]: Data = macro TypesFixtures.testIntersectionAndUnionMembersImpl[A]
  def testIntersectionOf[A, B, AAndB]: Data = macro TypesFixtures.testIntersectionOfImpl[A, B, AAndB]
  def testUnionOf[A, B, AOrB]: Data = macro TypesFixtures.testUnionOfImpl[A, B, AOrB]
  def testPrefixObject[A]: Data = macro TypesFixtures.testPrefixObjectImpl[A]
  def testPrefixObjectClassName[A]: String = macro TypesFixtures.testPrefixObjectClassNameImpl[A]
  def testPrefixObjectEnumerationValues[A]: List[String] = macro TypesFixtures.testPrefixObjectEnumerationValuesImpl[A]
  def testJvmEnum[A]: Data = macro TypesFixtures.testJvmEnumImpl[A]

  def testChildrenNames[A]: Data = macro TypesFixtures.testChildrenNamesImpl[A]

  def testChildrenFlags[A]: Data = macro TypesFixtures.testChildrenFlagsImpl[A]

  def testComparisons[A, B]: Data = macro TypesFixtures.testComparisonsImpl[A, B]

  def testTypeHierarchy[A, Parent]: Data = macro TypesFixtures.testTypeHierarchyImpl[A, Parent]

  def testBidirectionalCodecs: Data = macro TypesFixtures.testBidirectionalCodecsImpl

  def testNilAsCollectionCodecs: Data = macro TypesFixtures.testNilAsCollectionCodecsImpl

  def testOneWayCodecs: Data = macro TypesFixtures.testOneWayCodecsImpl

  def testUnionMembers[A]: Data = macro TypesFixtures.testUnionMembersImpl[A]

  def testOpaqueUnderlyingType[A]: Data = macro TypesFixtures.testOpaqueUnderlyingTypeImpl[A]

  def testTypeArguments[A]: Data = macro TypesFixtures.testTypeArgumentsImpl[A]

  def testIsProperType[A]: Data = macro TypesFixtures.testIsProperTypeImpl[A]

  def testDecompose1[A]: Data = macro TypesFixtures.testDecompose1Impl[A]

  def testDecompose2[A]: Data = macro TypesFixtures.testDecompose2Impl[A]

  def testMiniFunctorDerivation[A]: Data = macro TypesFixtures.testMiniFunctorDerivationImpl[A]

  def testDecomposeSummonName[A]: String = macro TypesFixtures.testDecomposeSummonNameImpl[A]

  def testCtorK1FromDiscoveredParts[A]: Data = macro TypesFixtures.testCtorK1FromDiscoveredPartsImpl[A]

  def testLambdaOverTypeConstructor[A, AppliedToOption]: Data =
    macro TypesFixtures.testLambdaOverTypeConstructorImpl[A, AppliedToOption]

  def testLambdaOverProperType[A, AppliedToInt]: Data =
    macro TypesFixtures.testLambdaOverProperTypeImpl[A, AppliedToInt]

  def testLambdaOverTwoTypes[A, AppliedToIntString]: Data =
    macro TypesFixtures.testLambdaOverTwoTypesImpl[A, AppliedToIntString]

  def testLambdaOverInvalidParams: Data = macro TypesFixtures.testLambdaOverInvalidParamsImpl

  def testTypeConstructorPrimitives[A]: Data = macro TypesFixtures.testTypeConstructorPrimitivesImpl[A]

  def testTypeConstructorPrimitivesOfExpr[A](expr: A): Data =
    macro TypesFixtures.testTypeConstructorPrimitivesOfExprImpl[A]

  def testDecomposesTo[A, Expected]: Data = macro TypesFixtures.testDecomposesToImpl[A, Expected]

  def testSameTypeConstructorAndReapply[A, B]: Data = macro TypesFixtures.testSameTypeConstructorAndReapplyImpl[A, B]

  def testFunctionType[A]: Data = macro TypesFixtures.testFunctionTypeImpl[A]

  def testPseudoCompanionObject[A]: Data = macro TypesFixtures.testPseudoCompanionObjectImpl[A]
  def testPseudoCompanionObjectValue[A]: Any = macro TypesFixtures.testPseudoCompanionObjectValueImpl[A]

  def testCtor1OfOwnTypeParameter[F[_]]: String = macro TypesFixtures.testCtor1OfOwnTypeParameterImpl[F]
  def testCtor2OfOwnTypeParameter[F[_, _]]: String = macro TypesFixtures.testCtor2OfOwnTypeParameterImpl[F]
  def testCtor1ArgumentOrder[F[_], A]: Data = macro TypesFixtures.testCtor1ArgumentOrderImpl[F, A]
  def testCtor2ArgumentOrder[F[_, _], A]: Data = macro TypesFixtures.testCtor2ArgumentOrderImpl[F, A]
  def testCtor3ArgumentOrder[F[_, _, _], A]: Data = macro TypesFixtures.testCtor3ArgumentOrderImpl[F, A]
  def testReversed22ArgumentOrder: Data = macro TypesFixtures.testReversed22ArgumentOrderImpl
  def testQuoteApplyingCtor1OfOwnTypeParameter[F[_]]: String =
    macro TypesFixtures.testQuoteApplyingCtor1OfOwnTypeParameterImpl[F]
  def testCtorK1OfOwnTypeParameter[Alg[_[_]]]: String = macro TypesFixtures.testCtorK1OfOwnTypeParameterImpl[Alg]
  def testQuoteApplyingCtorK1OfOwnTypeParameter[Alg[_[_]]]: String =
    macro TypesFixtures.testQuoteApplyingCtorK1OfOwnTypeParameterImpl[Alg]
  def testQuoteWithCtorK1OfOwnTypeParameter[Alg[_[_]]]: String =
    macro TypesFixtures.testQuoteWithCtorK1OfOwnTypeParameterImpl[Alg]

  def testLazyTypeScopeSafety: Data = macro TypesFixtures.testLazyTypeScopeSafetyImpl

  def testBuiltInPredicates[A]: Data = macro TypesFixtures.testBuiltInPredicatesImpl[A]
  def testHierarchyLists[A]: Data = macro TypesFixtures.testHierarchyListsImpl[A]
  def testChildrenList[A]: Data = macro TypesFixtures.testChildrenListImpl[A]
  def testExhaustiveChildren[A]: Data = macro TypesFixtures.testExhaustiveChildrenImpl[A]
  def testCompanionObject[A]: Data = macro TypesFixtures.testCompanionObjectImpl[A]
  def testCompanionUnapplyCount[A]: Data = macro TypesFixtures.testCompanionUnapplyCountImpl[A]
  def testCompanionObjectValue[A]: Any = macro TypesFixtures.testCompanionObjectValueImpl[A]
  def testJavaBeanVisibility[A]: Data = macro TypesFixtures.testJavaBeanVisibilityImpl[A]
  def testTypeCacheAndLazy: Data = macro TypesFixtures.testTypeCacheAndLazyImpl
  def testTypeCodecDecoding: Data = macro TypesFixtures.testTypeCodecDecodingImpl
}

package hearth
package typed

import hearth.data.Data

object TypesFixtures extends TypesFixturesVersionSpecific {

  @CrossMacro
  def testNamesPrinters[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testNamesPrinters[A])

  @CrossMacro
  def testClassOfType[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testClassOfType[A])

  @CrossMacro
  def testPosition[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testPosition[A])

  @CrossMacro
  def testChildren[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testChildren[A])

  @CrossMacro
  def testAnnotations[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testAnnotations[A])

  @CrossMacro
  def testAnnotationTypeComparison[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testAnnotationTypeComparison[A])

  @CrossMacro
  def testAvailability[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testAvailability[A])

  @CrossMacro
  def testMethodsAvailableAtCallSite[A]: Data =
    CrossMacroBundle[TypesFixturesBundle](_.testMethodsAvailableAtCallSite[A])

  @CrossMacro
  def testMethodVisibilities[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testMethodVisibilities[A])

  @CrossMacro
  def testCaseFieldVisibilities[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testCaseFieldVisibilities[A])

  @CrossMacro
  def testShortName[A]: String = CrossMacroBundle[TypesFixturesBundle](_.testShortName[A])

  @CrossMacro
  def testFlags[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testFlags[A])

  @CrossMacro
  def testTypeMembers[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testTypeMembers[A])

  @CrossMacro
  def testSymbolFullName[A]: String = CrossMacroBundle[TypesFixturesBundle](_.testSymbolFullName[A])

  @CrossMacro
  def testKindFlagsOfWildcard[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testKindFlagsOfWildcard[A])

  @CrossMacro
  def testKindFlagsOfTypeArguments[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testKindFlagsOfTypeArguments[A])

  @CrossMacro
  def testIntersectionAndUnionMembers[A]: Data =
    CrossMacroBundle[TypesFixturesBundle](_.testIntersectionAndUnionMembers[A])

  @CrossMacro
  def testIntersectionOf[A, B, AAndB]: Data = CrossMacroBundle[TypesFixturesBundle](_.testIntersectionOf[A, B, AAndB])

  @CrossMacro
  def testUnionOf[A, B, AOrB]: Data = CrossMacroBundle[TypesFixturesBundle](_.testUnionOf[A, B, AOrB])

  @CrossMacro
  def testPrefixObject[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testPrefixObject[A])

  @CrossMacro
  def testPrefixObjectClassName[A]: String = CrossMacroBundle[TypesFixturesBundle](_.testPrefixObjectClassName[A])

  @CrossMacro
  def testPrefixObjectEnumerationValues[A]: List[String] =
    CrossMacroBundle[TypesFixturesBundle](_.testPrefixObjectEnumerationValues[A])

  @CrossMacro
  def testJvmEnum[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testJvmEnum[A])

  @CrossMacro
  def testChildrenNames[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testChildrenNames[A])

  @CrossMacro
  def testChildrenFlags[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testChildrenFlags[A])

  @CrossMacro
  def testComparisons[A, B]: Data = CrossMacroBundle[TypesFixturesBundle](_.testComparisons[A, B])

  @CrossMacro
  def testTypeHierarchy[A, Parent]: Data = CrossMacroBundle[TypesFixturesBundle](_.testTypeHierarchy[A, Parent])

  @CrossMacro
  def testBidirectionalCodecs: Data = CrossMacroBundle[TypesFixturesBundle](_.testBidirectionalCodecs)

  @CrossMacro
  def testNilAsCollectionCodecs: Data = CrossMacroBundle[TypesFixturesBundle](_.testNilAsCollectionCodecs)

  @CrossMacro
  def testOneWayCodecs: Data = CrossMacroBundle[TypesFixturesBundle](_.testOneWayCodecs)

  @CrossMacro
  def testUnionMembers[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testUnionMembers[A])

  @CrossMacro
  def testOpaqueUnderlyingType[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testOpaqueUnderlyingType[A])

  @CrossMacro
  def testTypeArguments[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testTypeArguments[A])

  @CrossMacro
  def testIsProperType[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testIsProperType[A])

  @CrossMacro
  def testDecompose1[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testDecompose1[A])

  @CrossMacro
  def testDecompose2[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testDecompose2[A])

  @CrossMacro
  def testMiniFunctorDerivation[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testMiniFunctorDerivation[A])

  @CrossMacro
  def testDecomposeSummonName[A]: String = CrossMacroBundle[TypesFixturesBundle](_.testDecomposeSummonName[A])

  @CrossMacro
  def testCtorK1FromDiscoveredParts[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testCtorK1FromDiscoveredParts[A])

  @CrossMacro
  def testLambdaOverTypeConstructor[A, AppliedToOption]: Data =
    CrossMacroBundle[TypesFixturesBundle](_.testLambdaOverTypeConstructor[A, AppliedToOption])

  @CrossMacro
  def testLambdaOverProperType[A, AppliedToInt]: Data =
    CrossMacroBundle[TypesFixturesBundle](_.testLambdaOverProperType[A, AppliedToInt])

  @CrossMacro
  def testLambdaOverTwoTypes[A, AppliedToIntString]: Data =
    CrossMacroBundle[TypesFixturesBundle](_.testLambdaOverTwoTypes[A, AppliedToIntString])

  @CrossMacro
  def testLambdaOverInvalidParams: Data = CrossMacroBundle[TypesFixturesBundle](_.testLambdaOverInvalidParams)

  @CrossMacro
  def testTypeConstructorPrimitives[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testTypeConstructorPrimitives[A])

  @CrossMacro
  def testTypeConstructorPrimitivesOfExpr[A](expr: A): Data =
    CrossMacroBundle[TypesFixturesBundle](_.testTypeConstructorPrimitivesOfExpr[A](expr))

  @CrossMacro
  def testDecomposesTo[A, Expected]: Data = CrossMacroBundle[TypesFixturesBundle](_.testDecomposesTo[A, Expected])

  @CrossMacro
  def testSameTypeConstructorAndReapply[A, B]: Data =
    CrossMacroBundle[TypesFixturesBundle](_.testSameTypeConstructorAndReapply[A, B])

  @CrossMacro
  def testFunctionType[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testFunctionType[A])

  @CrossMacro
  def testPseudoCompanionObject[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testPseudoCompanionObject[A])

  @CrossMacro
  def testPseudoCompanionObjectValue[A]: Any =
    CrossMacroBundle[TypesFixturesBundle](_.testPseudoCompanionObjectValue[A])

  @CrossMacro
  def testReversed22ArgumentOrder: Data = CrossMacroBundle[TypesFixturesBundle](_.testReversed22ArgumentOrder)

  @CrossMacro
  def testLazyTypeScopeSafety: Data = CrossMacroBundle[TypesFixturesBundle](_.testLazyTypeScopeSafety)

  @CrossMacro
  def testBuiltInPredicates[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testBuiltInPredicates[A])

  @CrossMacro
  def testHierarchyLists[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testHierarchyLists[A])

  @CrossMacro
  def testChildrenList[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testChildrenList[A])

  @CrossMacro
  def testExhaustiveChildren[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testExhaustiveChildren[A])

  @CrossMacro
  def testCompanionObject[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testCompanionObject[A])

  @CrossMacro
  def testCompanionUnapplyCount[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testCompanionUnapplyCount[A])

  @CrossMacro
  def testCompanionObjectValue[A]: Any = CrossMacroBundle[TypesFixturesBundle](_.testCompanionObjectValue[A])

  @CrossMacro
  def testJavaBeanVisibility[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testJavaBeanVisibility[A])

  @CrossMacro
  def testTypeCacheAndLazy: Data = CrossMacroBundle[TypesFixturesBundle](_.testTypeCacheAndLazy)

  @CrossMacro
  def testTypeCodecDecoding: Data = CrossMacroBundle[TypesFixturesBundle](_.testTypeCodecDecoding)

  // Called with polymorphic function and union types, so only by Scala 3 tests.
  @CrossMacro
  def testPolyFunctionType[A]: Data = CrossMacroBundle[TypesFixturesBundle](_.testPolyFunctionType[A])

  @CrossMacro
  def testPolyFunctionApplyAtInt[A](function: A, arg: Int): Any =
    CrossMacroBundle[TypesFixturesBundle](_.testPolyFunctionApplyAtInt[A](function, arg))

  @CrossMacro
  def testUnionTypeTests[A, Member]: Data = CrossMacroBundle[TypesFixturesBundle](_.testUnionTypeTests[A, Member])
}

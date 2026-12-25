package hearth
package typed

import hearth.data.Data

import scala.quoted.*

final private class TypesFixtures(q: Quotes) extends MacroCommonsScala3(using q), TypesFixturesImpl {

  // `Type.Ctor*.of` is rewritten by the cross-quotes plugin inside the macro bundle (here), from the macro's own type
  // parameter - as derivation entry points do.
  def ctor1OfOwnTypeParameter[F[_]: scala.quoted.Type]: Expr[String] = testCtor1OfOwnTypeParameter[F](Type.Ctor1.of[F])
  def ctor2OfOwnTypeParameter[F[_, _]: scala.quoted.Type]: Expr[String] =
    testCtor2OfOwnTypeParameter[F](Type.Ctor2.of[F])
  def ctor1ArgumentOrder[F[_]: scala.quoted.Type, A: scala.quoted.Type]: Expr[Data] =
    testCtor1ArgumentOrder[F, A](Type.Ctor1.of[F])
  def ctor2ArgumentOrder[F[_, _]: scala.quoted.Type, A: scala.quoted.Type]: Expr[Data] =
    testCtor2ArgumentOrder[F, A](Type.Ctor2.of[F])
  def quoteApplyingCtor1OfOwnTypeParameter[F[_]: scala.quoted.Type]: Expr[String] =
    testQuoteApplyingCtor1OfOwnTypeParameter[F](Type.Ctor1.of[F])
  def ctor3ArgumentOrder[F[_, _, _]: scala.quoted.Type, A: scala.quoted.Type]: Expr[Data] =
    testCtor3ArgumentOrder[F, A](Type.Ctor3.of[F])
  @scala.annotation.nowarn("msg=unused local definition") // left behind by the plugin's `CtorK1.of` expansion
  def ctorK1OfOwnTypeParameter[Alg[_[_]]: scala.quoted.Type]: Expr[String] =
    testCtorK1OfOwnTypeParameter[Alg](Type.CtorK1.of[Alg])
  @scala.annotation.nowarn("msg=unused local definition")
  def quoteApplyingCtorK1OfOwnTypeParameter[Alg[_[_]]: scala.quoted.Type]: Expr[String] =
    testQuoteApplyingCtorK1OfOwnTypeParameter[Alg](Type.CtorK1.of[Alg])
  @scala.annotation.nowarn("msg=unused local definition")
  def quoteWithCtorK1OfOwnTypeParameter[Alg[_[_]]: scala.quoted.Type]: Expr[String] =
    testQuoteWithCtorK1OfOwnTypeParameter[Alg](Type.CtorK1.of[Alg])

  /** `Type.CtorN.fromUntyped` has to match an ordinary alias of a type application (also of an opaque type) just like
    * the dealiased type - without unwrapping the opaque type itself.
    */
  def testCtorFromUntypedOnAliases[A: Type]: Expr[Data] = {
    given quotes: scala.quoted.Quotes = CrossQuotes.ctx
    import quotes.reflect.TypeRepr
    import hearth.examples.opaqueunderlying.{Refined, Wrapper}
    val refined = Type.Ctor2.fromUntyped[Refined](TypeRepr.of[Refined].asInstanceOf[UntypedType])
    val wrapper = Type.Ctor1.fromUntyped[Wrapper](TypeRepr.of[Wrapper].asInstanceOf[UntypedType])
    val list = Type.Ctor1.fromUntyped[List](TypeRepr.of[List].asInstanceOf[UntypedType])
    Expr(
      Data.map(
        "Refined" -> Data(refined.unapply(Type[A]).fold("<no match>") { case (a, c) =>
          s"${a.plainPrint}, ${c.plainPrint}"
        }),
        "Wrapper" -> Data(wrapper.unapply(Type[A]).fold("<no match>")(_.plainPrint)),
        "List" -> Data(list.unapply(Type[A]).fold("<no match>")(_.plainPrint))
      )
    )
  }

  @scala.annotation.nowarn
  def testTupleXXLCodec: Expr[Data] = {
    def oneWay[A: TypeCodec](value: A): Data = {
      val encoded = Type(value)
      Data.map(
        "encoded" -> Data(encoded.plainPrint)
      )
    }
    // Use scala.quoted.Type.of directly to avoid the cross-quotes plugin expansion
    // which would try to summon implicit Type["a"]/Type["b"] and loop.
    given quotes: scala.quoted.Quotes = CrossQuotes.ctx
    implicit val a: Type["a"] = scala.quoted.Type.of["a"].asInstanceOf[Type["a"]]
    implicit val b: Type["b"] = scala.quoted.Type.of["b"].asInstanceOf[Type["b"]]
    Expr(
      Data.map(
        "23-element tuple" -> oneWay[
          (
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a",
              "b",
              "a"
          )
        ](
          (
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a",
            "b": "b",
            "a": "a"
          )
        )
      )
    )
  }

  def wildcardUpperBoundedBy[A: Type]: ?? =
    UntypedType.as_??(
      quotes.reflect.TypeBounds(quotes.reflect.TypeRepr.of[Nothing], UntypedType.fromTyped[A])
    )

}

object TypesFixtures {

  inline def testNamesPrinters[A]: Data = ${ testNamesPrintersImpl[A] }
  private def testNamesPrintersImpl[A: Type](using q: Quotes): Expr[Data] = new TypesFixtures(q).testNamesPrinters[A]

  inline def testClassOfType[A]: Data = ${ testClassOfTypeImpl[A] }
  private def testClassOfTypeImpl[A: Type](using q: Quotes): Expr[Data] = new TypesFixtures(q).testClassOfType[A]

  inline def testPosition[A]: Data = ${ testPositionImpl[A] }
  private def testPositionImpl[A: Type](using q: Quotes): Expr[Data] = new TypesFixtures(q).testPosition[A]

  inline def testChildren[A]: Data = ${ testChildrenImpl[A] }
  private def testChildrenImpl[A: Type](using q: Quotes): Expr[Data] = new TypesFixtures(q).testChildren[A]

  inline def testAnnotations[A]: Data = ${ testAnnotationsImpl[A] }
  private def testAnnotationsImpl[A: Type](using q: Quotes): Expr[Data] = new TypesFixtures(q).testAnnotations[A]

  inline def testAnnotationTypeComparison[A]: Data = ${ testAnnotationTypeComparisonImpl[A] }
  private def testAnnotationTypeComparisonImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testAnnotationTypeComparison[A]

  inline def testMethodsAvailableAtCallSite[A]: Data = ${ testMethodsAvailableAtCallSiteImpl[A] }
  private def testMethodsAvailableAtCallSiteImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testMethodsAvailableAtCallSite[A]

  inline def testMethodVisibilities[A]: Data = ${ testMethodVisibilitiesImpl[A] }
  private def testMethodVisibilitiesImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testMethodVisibilities[A]

  inline def testCaseFieldVisibilities[A]: Data = ${ testCaseFieldVisibilitiesImpl[A] }
  private def testCaseFieldVisibilitiesImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testCaseFieldVisibilities[A]

  inline def testAvailability[A]: Data = ${ testAvailabilityImpl[A] }
  private def testAvailabilityImpl[A: Type](using q: Quotes): Expr[Data] = new TypesFixtures(q).testAvailability[A]

  inline def testShortName[A]: String = ${ testShortNameImpl[A] }
  private def testShortNameImpl[A: Type](using q: Quotes): Expr[String] = new TypesFixtures(q).testShortName[A]

  inline def testFlags[A]: Data = ${ testFlagsImpl[A] }
  private def testFlagsImpl[A: Type](using q: Quotes): Expr[Data] = new TypesFixtures(q).testFlags[A]

  inline def testKindFlagsOfWildcard[A]: Data = ${ testKindFlagsOfWildcardImpl[A] }
  private def testKindFlagsOfWildcardImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testKindFlagsOfWildcard[A]

  inline def testKindFlagsOfTypeArguments[A]: Data = ${ testKindFlagsOfTypeArgumentsImpl[A] }
  private def testKindFlagsOfTypeArgumentsImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testKindFlagsOfTypeArguments[A]

  inline def testTypeMembers[A]: Data = ${ testTypeMembersImpl[A] }
  private def testTypeMembersImpl[A: Type](using q: Quotes): Expr[Data] = new TypesFixtures(q).testTypeMembers[A]

  inline def testSymbolFullName[A]: String = ${ testSymbolFullNameImpl[A] }
  private def testSymbolFullNameImpl[A: Type](using q: Quotes): Expr[String] =
    new TypesFixtures(q).testSymbolFullName[A]

  inline def testIntersectionAndUnionMembers[A]: Data = ${ testIntersectionAndUnionMembersImpl[A] }
  private def testIntersectionAndUnionMembersImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testIntersectionAndUnionMembers[A]

  inline def testIntersectionOf[A, B, AAndB]: Data = ${ testIntersectionOfImpl[A, B, AAndB] }
  private def testIntersectionOfImpl[A: Type, B: Type, AAndB: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testIntersectionOf[A, B, AAndB]

  inline def testUnionOf[A, B, AOrB]: Data = ${ testUnionOfImpl[A, B, AOrB] }
  private def testUnionOfImpl[A: Type, B: Type, AOrB: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testUnionOf[A, B, AOrB]

  inline def testPrefixObject[A]: Data = ${ testPrefixObjectImpl[A] }
  private def testPrefixObjectImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testPrefixObject[A]

  inline def testPrefixObjectClassName[A]: String = ${ testPrefixObjectClassNameImpl[A] }
  private def testPrefixObjectClassNameImpl[A: Type](using q: Quotes): Expr[String] =
    new TypesFixtures(q).testPrefixObjectClassName[A]

  inline def testPrefixObjectEnumerationValues[A]: List[String] = ${ testPrefixObjectEnumerationValuesImpl[A] }
  private def testPrefixObjectEnumerationValuesImpl[A: Type](using q: Quotes): Expr[List[String]] =
    new TypesFixtures(q).testPrefixObjectEnumerationValues[A]

  inline def testJvmEnum[A]: Data = ${ testJvmEnumImpl[A] }
  private def testJvmEnumImpl[A: Type](using q: Quotes): Expr[Data] = new TypesFixtures(q).testJvmEnum[A]

  inline def testChildrenNames[A]: Data = ${ testChildrenNamesImpl[A] }
  private def testChildrenNamesImpl[A: Type](using q: Quotes): Expr[Data] = new TypesFixtures(q).testChildrenNames[A]

  inline def testChildrenFlags[A]: Data = ${ testChildrenFlagsImpl[A] }
  private def testChildrenFlagsImpl[A: Type](using q: Quotes): Expr[Data] = new TypesFixtures(q).testChildrenFlags[A]

  inline def testComparisons[A, B]: Data = ${ testComparisonsImpl[A, B] }
  private def testComparisonsImpl[A: Type, B: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testComparisons[A, B]

  inline def testTypeHierarchy[A, Parent]: Data = ${ testTypeHierarchyImpl[A, Parent] }
  private def testTypeHierarchyImpl[A: Type, Parent: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testTypeHierarchy[A, Parent]

  inline def testBidirectionalCodecs: Data = ${ testBidirectionalCodecsImpl }
  private def testBidirectionalCodecsImpl(using q: Quotes): Expr[Data] = new TypesFixtures(q).testBidirectionalCodecs

  inline def testNilAsCollectionCodecs: Data = ${ testNilAsCollectionCodecsImpl }
  private def testNilAsCollectionCodecsImpl(using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testNilAsCollectionCodecs

  inline def testOneWayCodecs: Data = ${ testOneWayCodecsImpl }
  private def testOneWayCodecsImpl(using q: Quotes): Expr[Data] = new TypesFixtures(q).testOneWayCodecs

  inline def testUnionMembers[A]: Data = ${ testUnionMembersImpl[A] }
  private def testUnionMembersImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testUnionMembers[A]

  inline def testCtorFromUntypedOnAliases[A]: Data = ${ testCtorFromUntypedOnAliasesImpl[A] }
  private def testCtorFromUntypedOnAliasesImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testCtorFromUntypedOnAliases[A]

  inline def testOpaqueUnderlyingType[A]: Data = ${ testOpaqueUnderlyingTypeImpl[A] }
  private def testOpaqueUnderlyingTypeImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testOpaqueUnderlyingType[A]

  inline def testTupleXXLCodec: Data = ${ testTupleXXLCodecImpl }
  private def testTupleXXLCodecImpl(using q: Quotes): Expr[Data] = new TypesFixtures(q).testTupleXXLCodec

  inline def testTypeArguments[A]: Data = ${ testTypeArgumentsImpl[A] }
  private def testTypeArgumentsImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testTypeArguments[A]

  inline def testDecompose1[A]: Data = ${ testDecompose1Impl[A] }
  private def testDecompose1Impl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testDecompose1[A]

  inline def testDecompose2[A]: Data = ${ testDecompose2Impl[A] }
  private def testDecompose2Impl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testDecompose2[A]

  inline def testMiniFunctorDerivation[A]: Data = ${ testMiniFunctorDerivationImpl[A] }
  private def testMiniFunctorDerivationImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testMiniFunctorDerivation[A]

  inline def testDecomposeSummonName[A]: String = ${ testDecomposeSummonNameImpl[A] }
  private def testDecomposeSummonNameImpl[A: Type](using q: Quotes): Expr[String] =
    new TypesFixtures(q).testDecomposeSummonName[A]

  inline def testCtorK1FromDiscoveredParts[A]: Data = ${ testCtorK1FromDiscoveredPartsImpl[A] }
  private def testCtorK1FromDiscoveredPartsImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testCtorK1FromDiscoveredParts[A]

  inline def testLambdaOverTypeConstructor[A, AppliedToOption]: Data =
    ${ testLambdaOverTypeConstructorImpl[A, AppliedToOption] }
  private def testLambdaOverTypeConstructorImpl[A: Type, AppliedToOption: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testLambdaOverTypeConstructor[A, AppliedToOption]

  inline def testLambdaOverProperType[A, AppliedToInt]: Data = ${ testLambdaOverProperTypeImpl[A, AppliedToInt] }
  private def testLambdaOverProperTypeImpl[A: Type, AppliedToInt: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testLambdaOverProperType[A, AppliedToInt]

  inline def testLambdaOverTwoTypes[A, AppliedToIntString]: Data =
    ${ testLambdaOverTwoTypesImpl[A, AppliedToIntString] }
  private def testLambdaOverTwoTypesImpl[A: Type, AppliedToIntString: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testLambdaOverTwoTypes[A, AppliedToIntString]

  inline def testLambdaOverInvalidParams: Data = ${ testLambdaOverInvalidParamsImpl }
  private def testLambdaOverInvalidParamsImpl(using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testLambdaOverInvalidParams

  inline def testTypeConstructorPrimitives[A]: Data = ${ testTypeConstructorPrimitivesImpl[A] }
  private def testTypeConstructorPrimitivesImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testTypeConstructorPrimitives[A]

  inline def testTypeConstructorPrimitivesOfExpr[A](inline expr: A): Data =
    ${ testTypeConstructorPrimitivesOfExprImpl[A]('expr) }
  private def testTypeConstructorPrimitivesOfExprImpl[A: Type](expr: Expr[A])(using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testTypeConstructorPrimitivesOfExpr[A](expr)

  inline def testDecomposesTo[A, Expected]: Data = ${ testDecomposesToImpl[A, Expected] }
  private def testDecomposesToImpl[A: Type, Expected: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testDecomposesTo[A, Expected]

  inline def testSameTypeConstructorAndReapply[A, B]: Data = ${ testSameTypeConstructorAndReapplyImpl[A, B] }
  private def testSameTypeConstructorAndReapplyImpl[A: Type, B: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testSameTypeConstructorAndReapply[A, B]

  inline def testFunctionType[A]: Data = ${ testFunctionTypeImpl[A] }
  private def testFunctionTypeImpl[A: Type](using q: Quotes): Expr[Data] = new TypesFixtures(q).testFunctionType[A]

  inline def testPolyFunctionType[A]: Data = ${ testPolyFunctionTypeImpl[A] }
  private def testPolyFunctionTypeImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testPolyFunctionType[A]

  inline def testPolyFunctionApplyAtInt[A](inline function: A, inline arg: Int): Any = ${
    testPolyFunctionApplyAtIntImpl[A]('function, 'arg)
  }
  private def testPolyFunctionApplyAtIntImpl[A: Type](function: Expr[A], arg: Expr[Int])(using q: Quotes): Expr[Any] =
    new TypesFixtures(q).testPolyFunctionApplyAtInt[A](function, arg)

  inline def testPseudoCompanionObject[A]: Data = ${ testPseudoCompanionObjectImpl[A] }
  private def testPseudoCompanionObjectImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testPseudoCompanionObject[A]

  inline def testPseudoCompanionObjectValue[A]: Any = ${ testPseudoCompanionObjectValueImpl[A] }
  private def testPseudoCompanionObjectValueImpl[A: Type](using q: Quotes): Expr[Any] =
    new TypesFixtures(q).testPseudoCompanionObjectValue[A]

  inline def testCtor1OfOwnTypeParameter[F[_]]: String = ${ testCtor1OfOwnTypeParameterImpl[F] }
  private def testCtor1OfOwnTypeParameterImpl[F[_]: Type](using q: Quotes): Expr[String] =
    new TypesFixtures(q).ctor1OfOwnTypeParameter[F]

  inline def testCtor2OfOwnTypeParameter[F[_, _]]: String = ${ testCtor2OfOwnTypeParameterImpl[F] }
  private def testCtor2OfOwnTypeParameterImpl[F[_, _]: Type](using q: Quotes): Expr[String] =
    new TypesFixtures(q).ctor2OfOwnTypeParameter[F]

  inline def testCtor1ArgumentOrder[F[_], A]: Data = ${ testCtor1ArgumentOrderImpl[F, A] }
  private def testCtor1ArgumentOrderImpl[F[_]: Type, A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).ctor1ArgumentOrder[F, A]

  inline def testCtor2ArgumentOrder[F[_, _], A]: Data = ${ testCtor2ArgumentOrderImpl[F, A] }
  private def testCtor2ArgumentOrderImpl[F[_, _]: Type, A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).ctor2ArgumentOrder[F, A]

  inline def testCtor3ArgumentOrder[F[_, _, _], A]: Data = ${ testCtor3ArgumentOrderImpl[F, A] }
  private def testCtor3ArgumentOrderImpl[F[_, _, _]: Type, A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).ctor3ArgumentOrder[F, A]

  inline def testQuoteApplyingCtor1OfOwnTypeParameter[F[_]]: String = ${
    testQuoteApplyingCtor1OfOwnTypeParameterImpl[F]
  }
  private def testQuoteApplyingCtor1OfOwnTypeParameterImpl[F[_]: Type](using q: Quotes): Expr[String] =
    new TypesFixtures(q).quoteApplyingCtor1OfOwnTypeParameter[F]

  inline def testReversed22ArgumentOrder: Data = ${ testReversed22ArgumentOrderImpl }
  private def testReversed22ArgumentOrderImpl(using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testReversed22ArgumentOrder

  inline def testCtorK1OfOwnTypeParameter[Alg[_[_]]]: String = ${ testCtorK1OfOwnTypeParameterImpl[Alg] }
  private def testCtorK1OfOwnTypeParameterImpl[Alg[_[_]]: Type](using q: Quotes): Expr[String] =
    new TypesFixtures(q).ctorK1OfOwnTypeParameter[Alg]

  inline def testQuoteApplyingCtorK1OfOwnTypeParameter[Alg[_[_]]]: String = ${
    testQuoteApplyingCtorK1OfOwnTypeParameterImpl[Alg]
  }
  private def testQuoteApplyingCtorK1OfOwnTypeParameterImpl[Alg[_[_]]: Type](using q: Quotes): Expr[String] =
    new TypesFixtures(q).quoteApplyingCtorK1OfOwnTypeParameter[Alg]

  inline def testQuoteWithCtorK1OfOwnTypeParameter[Alg[_[_]]]: String = ${
    testQuoteWithCtorK1OfOwnTypeParameterImpl[Alg]
  }
  private def testQuoteWithCtorK1OfOwnTypeParameterImpl[Alg[_[_]]: Type](using q: Quotes): Expr[String] =
    new TypesFixtures(q).quoteWithCtorK1OfOwnTypeParameter[Alg]

  inline def testLazyTypeScopeSafety: Data = ${ testLazyTypeScopeSafetyImpl }
  private def testLazyTypeScopeSafetyImpl(using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testLazyTypeScopeSafety

  inline def testBuiltInPredicates[A]: Data = ${ testBuiltInPredicatesImpl[A] }
  private def testBuiltInPredicatesImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testBuiltInPredicates[A]

  inline def testHierarchyLists[A]: Data = ${ testHierarchyListsImpl[A] }
  private def testHierarchyListsImpl[A: Type](using q: Quotes): Expr[Data] = new TypesFixtures(q).testHierarchyLists[A]

  inline def testChildrenList[A]: Data = ${ testChildrenListImpl[A] }
  private def testChildrenListImpl[A: Type](using q: Quotes): Expr[Data] = new TypesFixtures(q).testChildrenList[A]

  inline def testExhaustiveChildren[A]: Data = ${ testExhaustiveChildrenImpl[A] }
  private def testExhaustiveChildrenImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testExhaustiveChildren[A]

  inline def testCompanionObject[A]: Data = ${ testCompanionObjectImpl[A] }
  private def testCompanionObjectImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testCompanionObject[A]
  inline def testCompanionUnapplyCount[A]: Data = ${ testCompanionUnapplyCountImpl[A] }
  private def testCompanionUnapplyCountImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testCompanionUnapplyCount[A]

  inline def testCompanionObjectValue[A]: Any = ${ testCompanionObjectValueImpl[A] }
  private def testCompanionObjectValueImpl[A: Type](using q: Quotes): Expr[Any] =
    new TypesFixtures(q).testCompanionObjectValue[A]

  inline def testJavaBeanVisibility[A]: Data = ${ testJavaBeanVisibilityImpl[A] }
  private def testJavaBeanVisibilityImpl[A: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testJavaBeanVisibility[A]

  inline def testTypeCacheAndLazy: Data = ${ testTypeCacheAndLazyImpl }
  private def testTypeCacheAndLazyImpl(using q: Quotes): Expr[Data] = new TypesFixtures(q).testTypeCacheAndLazy

  inline def testTypeCodecDecoding: Data = ${ testTypeCodecDecodingImpl }
  private def testTypeCodecDecodingImpl(using q: Quotes): Expr[Data] = new TypesFixtures(q).testTypeCodecDecoding

  inline def testUnionTypeTests[A, Member]: Data = ${ testUnionTypeTestsImpl[A, Member] }
  private def testUnionTypeTestsImpl[A: Type, Member: Type](using q: Quotes): Expr[Data] =
    new TypesFixtures(q).testUnionTypeTests[A, Member]

  inline def testIsProperType[A]: Data = ${ testIsProperTypeImpl[A] }
  private def testIsProperTypeImpl[A: Type](using q: Quotes): Expr[Data] = new TypesFixtures(q).testIsProperType[A]
}

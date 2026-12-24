package hearth
package typed

import hearth.data.Data

import scala.quoted.*

final private class MethodsFixtures(q: Quotes) extends MacroCommonsScala3(using q), MethodsFixturesImpl

object MethodsFixtures {

  inline def testExposesNameAndAge[A]: Data = ${ testExposesNameAndAgeImpl[A] }
  private def testExposesNameAndAgeImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testExposesNameAndAge[A]

  inline def testJavaAccessorNames[A]: Data = ${ testJavaAccessorNamesImpl[A] }
  private def testJavaAccessorNamesImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testJavaAccessorNames[A]

  inline def testFoldSubstitutesTypeArgs: Data = ${ testFoldSubstitutesTypeArgsImpl }
  private def testFoldSubstitutesTypeArgsImpl(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testFoldSubstitutesTypeArgs

  inline def testFoldResolvesDependentTypes: Data = ${ testFoldResolvesDependentTypesImpl }
  private def testFoldResolvesDependentTypesImpl(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testFoldResolvesDependentTypes

  inline def testConstructorsExtraction[A]: Data = ${ testConstructorsExtractionImpl[A] }
  private def testConstructorsExtractionImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testConstructorsExtraction[A]

  inline def testMethodsExtraction[A](inline excluding: String*): Data = ${
    testMethodsExtractionImpl[A]('excluding)
  }
  private def testMethodsExtractionImpl[A: Type](excluding: Expr[Seq[String]])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testMethodsExtraction[A](excluding)

  inline def testMethodAvailability[A](inline methodName: String): Data = ${
    testMethodAvailabilityImpl[A]('methodName)
  }
  private def testMethodAvailabilityImpl[A: Type](methodName: Expr[String])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testMethodAvailability[A](methodName)

  inline def testMethodDefaults[A](inline methodName: String): Data = ${
    testMethodDefaultsImpl[A]('methodName)
  }
  private def testMethodDefaultsImpl[A: Type](methodName: Expr[String])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testMethodDefaults[A](methodName)

  inline def testConstructWithDefaults[A](inline params: Int*): Data = ${
    testConstructWithDefaultsImpl[A]('params)
  }
  private def testConstructWithDefaultsImpl[A: Type](params: Expr[Seq[Int]])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testConstructWithDefaults[A](params)

  inline def testCallNoInstanceMethodWithDefaults[A](inline methodName: String)(inline params: Int*): Data = ${
    testCallNoInstanceMethodWithDefaultsImpl[A]('methodName, 'params)
  }
  private def testCallNoInstanceMethodWithDefaultsImpl[A: Type](methodName: Expr[String], params: Expr[Seq[Int]])(using
      q: Quotes
  ): Expr[Data] =
    new MethodsFixtures(q).testCallNoInstanceMethodWithDefaults[A](methodName)(params)

  inline def testCallInstanceMethodWithDefaults[A](inline instance: A)(inline methodName: String)(
      inline params: Int*
  ): Data = ${
    testCallInstanceMethodWithDefaultsImpl[A]('instance, 'methodName, 'params)
  }
  private def testCallInstanceMethodWithDefaultsImpl[A: Type](
      instance: Expr[A],
      methodName: Expr[String],
      params: Expr[Seq[Int]]
  )(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testCallInstanceMethodWithDefaults[A](instance)(methodName)(params)

  inline def testCallNoInstanceIntMethod[A](inline methodName: String)(inline params: Int*): Int = ${
    testCallNoInstanceIntMethodImpl[A]('methodName, 'params)
  }
  private def testCallNoInstanceIntMethodImpl[A: Type](methodName: Expr[String], params: Expr[Seq[Int]])(using
      q: Quotes
  ): Expr[Int] =
    new MethodsFixtures(q).testCallNoInstanceIntMethod[A](methodName)(params)

  inline def testCallInstanceIntMethod[A](inline instance: A)(inline methodName: String)(inline params: Int*): Int = ${
    testCallInstanceIntMethodImpl[A]('instance, 'methodName, 'params)
  }
  private def testCallInstanceIntMethodImpl[A: Type](
      instance: Expr[A],
      methodName: Expr[String],
      params: Expr[Seq[Int]]
  )(using q: Quotes): Expr[Int] =
    new MethodsFixtures(q).testCallInstanceIntMethod[A](instance)(methodName)(params)

  inline def testParameterProperties[A](inline methodName: String): Data = ${
    testParameterPropertiesImpl[A]('methodName)
  }
  private def testParameterPropertiesImpl[A: Type](methodName: Expr[String])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testParameterProperties[A](methodName)

  inline def testCallVarargIntMethod[A](inline instance: A)(inline methodName: String)(inline params: Int*): Int = ${
    testCallVarargIntMethodImpl[A]('instance, 'methodName, 'params)
  }
  private def testCallVarargIntMethodImpl[A: Type](
      instance: Expr[A],
      methodName: Expr[String],
      params: Expr[Seq[Int]]
  )(using q: Quotes): Expr[Int] =
    new MethodsFixtures(q).testCallVarargIntMethod[A](instance)(methodName)(params)

  inline def testConstructVarargCtor[A](inline params: String*): Data = ${
    testConstructVarargCtorImpl[A]('params)
  }
  private def testConstructVarargCtorImpl[A: Type](params: Expr[Seq[String]])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testConstructVarargCtor[A](params)

  inline def testAccessorMetadata[A](inline methodName: String): Data = ${ testAccessorMetadataImpl[A]('methodName) }
  private def testAccessorMetadataImpl[A: Type](methodName: Expr[String])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testAccessorMetadata[A](methodName)

  inline def testMethodPosition[A](inline methodName: String): Data = ${ testMethodPositionImpl[A]('methodName) }
  private def testMethodPositionImpl[A: Type](methodName: Expr[String])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testMethodPosition[A](methodName)

  inline def testMethodProperties[A](inline methodName: String): Data = ${
    testMethodPropertiesImpl[A]('methodName)
  }
  private def testMethodPropertiesImpl[A: Type](methodName: Expr[String])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testMethodProperties[A](methodName)

  inline def testMethodVisibility[A](inline methodName: String): Data = ${
    testMethodVisibilityImpl[A]('methodName)
  }
  private def testMethodVisibilityImpl[A: Type](methodName: Expr[String])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testMethodVisibility[A](methodName)

  inline def testMethodExpectations[A](inline methodName: String): Data = ${
    testMethodExpectationsImpl[A]('methodName)
  }
  private def testMethodExpectationsImpl[A: Type](methodName: Expr[String])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testMethodExpectations[A](methodName)

  inline def testConstructorExpectations[A]: Data = ${ testConstructorExpectationsImpl[A] }
  private def testConstructorExpectationsImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testConstructorExpectations[A]

  inline def testMethodAppliedToString[A](inline instance: A)(inline methodName: String): Data = ${
    testMethodAppliedToStringImpl[A]('instance, 'methodName)
  }
  private def testMethodAppliedToStringImpl[A: Type](instance: Expr[A], methodName: Expr[String])(using
      q: Quotes
  ): Expr[Data] =
    new MethodsFixtures(q).testMethodAppliedToString[A](instance)(methodName)

  inline def testConstructorAppliedToString[A]: Data = ${ testConstructorAppliedToStringImpl[A] }
  private def testConstructorAppliedToStringImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testConstructorAppliedToString[A]

  inline def testMethodOrdering[A]: Data = ${ testMethodOrderingImpl[A] }
  private def testMethodOrderingImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testMethodOrdering[A]

  inline def testMethodPrettyPrint[A](inline methodName: String): Data = ${
    testMethodPrettyPrintImpl[A]('methodName)
  }
  private def testMethodPrettyPrintImpl[A: Type](methodName: Expr[String])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testMethodPrettyPrint[A](methodName)

  inline def testBuildNullaryMethodsNamed[A](inline instance: A, inline methodName: String): Data = ${
    testBuildNullaryMethodsNamedImpl[A]('instance, 'methodName)
  }
  private def testBuildNullaryMethodsNamedImpl[A: Type](instance: Expr[A], methodName: Expr[String])(using
      q: Quotes
  ): Expr[Data] = new MethodsFixtures(q).testBuildNullaryMethodsNamed[A](instance, methodName)

  inline def testCallWithReceiverAndX[A](inline instance: A, inline methodName: String, inline x: Double): String = ${
    testCallWithReceiverAndXImpl[A]('instance, 'methodName, 'x)
  }
  private def testCallWithReceiverAndXImpl[A: Type](instance: Expr[A], methodName: Expr[String], x: Expr[Double])(using
      q: Quotes
  ): Expr[String] = new MethodsFixtures(q).testCallWithReceiverAndX[A](instance, methodName, x)

  inline def testCallInstanceViaFold[A](inline instance: A)(inline methodName: String)(inline params: Int*): Data = ${
    testCallInstanceViaFoldImpl[A]('instance, 'methodName, 'params)
  }
  private def testCallInstanceViaFoldImpl[A: Type](
      instance: Expr[A],
      methodName: Expr[String],
      params: Expr[Seq[Int]]
  )(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testCallInstanceViaFold[A](instance)(methodName)(params)

  inline def testCallConstructorViaFold[A](inline params: Int*): Data = ${
    testCallConstructorViaFoldImpl[A]('params)
  }
  private def testCallConstructorViaFoldImpl[A: Type](params: Expr[Seq[Int]])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testCallConstructorViaFold[A](params)

  inline def testCallInstanceViaFoldF[A](inline instance: A)(inline methodName: String)(inline params: Int*): Data = ${
    testCallInstanceViaFoldFImpl[A]('instance, 'methodName, 'params)
  }
  private def testCallInstanceViaFoldFImpl[A: Type](
      instance: Expr[A],
      methodName: Expr[String],
      params: Expr[Seq[Int]]
  )(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testCallInstanceViaFoldF[A](instance)(methodName)(params)

  inline def testCallInstanceViaFoldMissingArgs[A](inline instance: A)(inline methodName: String): Data = ${
    testCallInstanceViaFoldMissingArgsImpl[A]('instance, 'methodName)
  }
  private def testCallInstanceViaFoldMissingArgsImpl[A: Type](
      instance: Expr[A],
      methodName: Expr[String]
  )(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testCallInstanceViaFoldMissingArgs[A](instance)(methodName)

  inline def testConstructNamedTuple[A]: Data = ${ testConstructNamedTupleImpl[A] }
  private def testConstructNamedTupleImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testConstructNamedTuple[A]

  inline def testNamedTupleFieldExtraction[A](inline instance: A): Data = ${
    testNamedTupleFieldExtractionImpl[A]('instance)
  }
  private def testNamedTupleFieldExtractionImpl[A: Type](instance: Expr[A])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testNamedTupleFieldExtraction[A](instance)

  inline def testAnnotationDestructuring[A]: Data = ${ testAnnotationDestructuringImpl[A] }
  private def testAnnotationDestructuringImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testAnnotationDestructuring[A]

  inline def testTypeAnnotations[A]: Data = ${ testTypeAnnotationsImpl[A] }
  private def testTypeAnnotationsImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testTypeAnnotations[A]

  inline def testTypeAnnotationsViaKnownReturning[A]: Data = ${ testTypeAnnotationsViaKnownReturningImpl[A] }
  private def testTypeAnnotationsViaKnownReturningImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testTypeAnnotationsViaKnownReturning[A]

  inline def testParameterAnnotations[A](inline methodName: String): Data = ${
    testParameterAnnotationsImpl[A]('methodName)
  }
  private def testParameterAnnotationsImpl[A: Type](methodName: Expr[String])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testParameterAnnotations[A](methodName)

  inline def testConstructorParameterAnnotations[A]: Data = ${ testConstructorParameterAnnotationsImpl[A] }
  private def testConstructorParameterAnnotationsImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testConstructorParameterAnnotations[A]

  inline def testAnnotationsOfType[A](inline methodName: String): Data = ${
    testAnnotationsOfTypeImpl[A]('methodName)
  }
  private def testAnnotationsOfTypeImpl[A: Type](methodName: Expr[String])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testAnnotationsOfType[A](methodName)

  inline def testAnnotationValueDecoded[A]: Data = ${ testAnnotationValueDecodedImpl[A] }
  private def testAnnotationValueDecodedImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testAnnotationValueDecoded[A]

  inline def testFieldNamesFromAnnotations[A]: Data = ${ testFieldNameReproducerImpl[A] }
  private def testFieldNameReproducerImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testFieldNamesFromAnnotations[A]

  inline def testSplicedAnnotationValue[A](inline methodName: String): Data = ${
    testSplicedAnnotationValueImpl[A]('methodName)
  }
  private def testSplicedAnnotationValueImpl[A: Type](methodName: Expr[String])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testSplicedAnnotationValue[A](methodName)

  inline def testFoldAnonymousInstanceMethod[A](inline instance: A, inline methodName: String): Data = ${
    testFoldAnonymousInstanceMethodImpl[A]('instance, 'methodName)
  }
  private def testFoldAnonymousInstanceMethodImpl[A: Type](
      instance: Expr[A],
      methodName: Expr[String]
  )(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testFoldAnonymousInstanceMethod[A](instance, methodName)

  inline def testDefaultValueOnGenericMethod[A](inline instance: A, inline methodName: String): Data = ${
    testDefaultValueOnGenericMethodImpl[A]('instance, 'methodName)
  }
  private def testDefaultValueOnGenericMethodImpl[A: Type](
      instance: Expr[A],
      methodName: Expr[String]
  )(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testDefaultValueOnGenericMethod[A](instance, methodName)

  inline def testGenericMethodChain[A, R, T](inline instance: A)(inline methodName: String): Data = ${
    testGenericMethodChainImpl[A, R, T]('instance, 'methodName)
  }
  private def testGenericMethodChainImpl[A: Type, R: Type, T: Type](instance: Expr[A], methodName: Expr[String])(using
      q: Quotes
  ): Expr[Data] = new MethodsFixtures(q).testGenericMethodChain[A, R, T](instance)(methodName)

  inline def testGenericMethodChainApplyingConstructorOf[A, R, T](inline instance: A)(inline methodName: String): Data =
    ${ testGenericMethodChainApplyingConstructorOfImpl[A, R, T]('instance, 'methodName) }
  private def testGenericMethodChainApplyingConstructorOfImpl[A: Type, R: Type, T: Type](
      instance: Expr[A],
      methodName: Expr[String]
  )(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testGenericMethodChainApplyingConstructorOf[A, R, T](instance)(methodName)

  inline def testGenericMethodChainApplyingCtor1Of[A, R](inline instance: A)(inline methodName: String): Data = ${
    testGenericMethodChainApplyingCtor1OfImpl[A, R]('instance, 'methodName)
  }
  private def testGenericMethodChainApplyingCtor1OfImpl[A: Type, R: Type](instance: Expr[A], methodName: Expr[String])(
      using q: Quotes
  ): Expr[Data] = new MethodsFixtures(q).testGenericMethodChainApplyingCtor1Of[A, R](instance)(methodName)

  inline def testMethodSignatures[A](inline methodName: String): Data = ${ testMethodSignaturesImpl[A]('methodName) }
  private def testMethodSignaturesImpl[A: Type](methodName: Expr[String])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testMethodSignatures[A](methodName)

  inline def testConstructorSignatures[A]: Data = ${ testConstructorSignaturesImpl[A] }
  private def testConstructorSignaturesImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testConstructorSignatures[A]

  inline def testMethodFlags[A](inline methodName: String): Data = ${ testMethodFlagsImpl[A]('methodName) }
  private def testMethodFlagsImpl[A: Type](methodName: Expr[String])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testMethodFlags[A](methodName)

  inline def testConstructorFlags[A]: Data = ${ testConstructorFlagsImpl[A] }
  private def testConstructorFlagsImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testConstructorFlags[A]

  inline def testMethodAccessorsAndArity[A](inline methodName: String): Data = ${
    testMethodAccessorsAndArityImpl[A]('methodName)
  }
  private def testMethodAccessorsAndArityImpl[A: Type](methodName: Expr[String])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testMethodAccessorsAndArity[A](methodName)

  inline def testMethodParameters[A](inline methodName: String): Data = ${ testMethodParametersImpl[A]('methodName) }
  private def testMethodParametersImpl[A: Type](methodName: Expr[String])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testMethodParameters[A](methodName)

  inline def testConstructorParameters[A]: Data = ${ testConstructorParametersImpl[A] }
  private def testConstructorParametersImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testConstructorParameters[A]

  inline def testChainWalk[A](inline instance: A)(inline methodName: String)(inline params: Int*): Data = ${
    testChainWalkImpl[A]('instance, 'methodName, 'params)
  }
  private def testChainWalkImpl[A: Type](instance: Expr[A], methodName: Expr[String], params: Expr[Seq[Int]])(using
      q: Quotes
  ): Expr[Data] = new MethodsFixtures(q).testChainWalk[A](instance)(methodName)(params)

  inline def testConstructorChainWalk[A](inline params: Int*): Data = ${ testConstructorChainWalkImpl[A]('params) }
  private def testConstructorChainWalkImpl[A: Type](params: Expr[Seq[Int]])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testConstructorChainWalk[A](params)

  inline def testBuildWithWrongArgumentTypes[A](inline instance: A)(inline methodName: String): Data = ${
    testBuildWithWrongArgumentTypesImpl[A]('instance, 'methodName)
  }
  private def testBuildWithWrongArgumentTypesImpl[A: Type](instance: Expr[A], methodName: Expr[String])(using
      q: Quotes
  ): Expr[Data] = new MethodsFixtures(q).testBuildWithWrongArgumentTypes[A](instance)(methodName)

  inline def testFoldFEffects[A](inline instance: A)(inline methodName: String)(inline params: Int*): Data = ${
    testFoldFEffectsImpl[A]('instance, 'methodName, 'params)
  }
  private def testFoldFEffectsImpl[A: Type](instance: Expr[A], methodName: Expr[String], params: Expr[Seq[Int]])(using
      q: Quotes
  ): Expr[Data] = new MethodsFixtures(q).testFoldFEffects[A](instance)(methodName)(params)

  inline def testMethodListings[A]: Data = ${ testMethodListingsImpl[A] }
  private def testMethodListingsImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testMethodListings[A]

  inline def testCheapMemberListingsAgree[A]: Data = ${ testCheapMemberListingsAgreeImpl[A] }
  private def testCheapMemberListingsAgreeImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testCheapMemberListingsAgree[A]

  inline def testCheapMemberListings[A]: Data = ${ testCheapMemberListingsImpl[A] }
  private def testCheapMemberListingsImpl[A: Type](using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testCheapMemberListings[A]

  inline def testHasMethodsNamed[A](inline names: String*): Data = ${ testHasMethodsNamedImpl[A]('names) }
  private def testHasMethodsNamedImpl[A: Type](names: Expr[Seq[String]])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testHasMethodsNamed[A](names)
  inline def testAnnotationsReadFirst[A](inline name: String): Data = ${ testAnnotationsReadFirstImpl[A]('name) }
  private def testAnnotationsReadFirstImpl[A: Type](name: Expr[String])(using q: Quotes): Expr[Data] =
    new MethodsFixtures(q).testAnnotationsReadFirst[A](name)
}

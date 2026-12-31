package hearth
package typed

import hearth.data.Data

object MethodsFixtures {

  @CrossMacro
  def testExposesNameAndAge[A]: Data = CrossMacroBundle[MethodsFixturesImpl](_.testExposesNameAndAge[A])

  @CrossMacro
  def testJavaAccessorNames[A]: Data = CrossMacroBundle[MethodsFixturesImpl](_.testJavaAccessorNames[A])

  @CrossMacro
  def testFoldSubstitutesTypeArgs: Data = CrossMacroBundle[MethodsFixturesImpl](_.testFoldSubstitutesTypeArgs)

  @CrossMacro
  def testFoldResolvesDependentTypes: Data = CrossMacroBundle[MethodsFixturesImpl](_.testFoldResolvesDependentTypes)

  @CrossMacro
  def testConstructorsExtraction[A]: Data = CrossMacroBundle[MethodsFixturesImpl](_.testConstructorsExtraction[A])

  @CrossMacro
  def testMethodsExtraction[A](excluding: String*): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testMethodsExtraction[A](excluding))

  @CrossMacro
  def testMethodDefaults[A](methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testMethodDefaults[A](methodName))

  @CrossMacro
  def testConstructWithDefaults[A](params: Int*): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testConstructWithDefaults[A](params))

  @CrossMacro
  def testCallNoInstanceMethodWithDefaults[A](methodName: String)(params: Int*): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testCallNoInstanceMethodWithDefaults[A](methodName)(params))

  @CrossMacro
  def testCallInstanceMethodWithDefaults[A](instance: A)(methodName: String)(params: Int*): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testCallInstanceMethodWithDefaults[A](instance)(methodName)(params))

  @CrossMacro
  def testCallNoInstanceIntMethod[A](methodName: String)(params: Int*): Int =
    CrossMacroBundle[MethodsFixturesImpl](_.testCallNoInstanceIntMethod[A](methodName)(params))

  @CrossMacro
  def testCallInstanceIntMethod[A](instance: A)(methodName: String)(params: Int*): Int =
    CrossMacroBundle[MethodsFixturesImpl](_.testCallInstanceIntMethod[A](instance)(methodName)(params))

  @CrossMacro
  def testParameterProperties[A](methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testParameterProperties[A](methodName))

  @CrossMacro
  def testMethodProperties[A](methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testMethodProperties[A](methodName))

  @CrossMacro
  def testAccessorMetadata[A](methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testAccessorMetadata[A](methodName))

  @CrossMacro
  def testMethodPosition[A](methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testMethodPosition[A](methodName))

  @CrossMacro
  def testMethodVisibility[A](methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testMethodVisibility[A](methodName))

  @CrossMacro
  def testCallVarargIntMethod[A](instance: A)(methodName: String)(params: Int*): Int =
    CrossMacroBundle[MethodsFixturesImpl](_.testCallVarargIntMethod[A](instance)(methodName)(params))

  @CrossMacro
  def testConstructVarargCtor[A](params: String*): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testConstructVarargCtor[A](params))

  @CrossMacro
  def testMethodOrdering[A]: Data = CrossMacroBundle[MethodsFixturesImpl](_.testMethodOrdering[A])

  @CrossMacro
  def testMethodExpectations[A](methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testMethodExpectations[A](methodName))

  @CrossMacro
  def testConstructorExpectations[A]: Data = CrossMacroBundle[MethodsFixturesImpl](_.testConstructorExpectations[A])

  @CrossMacro
  def testMethodAppliedToString[A](instance: A)(methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testMethodAppliedToString[A](instance)(methodName))

  @CrossMacro
  def testConstructorAppliedToString[A]: Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testConstructorAppliedToString[A])

  @CrossMacro
  def testMethodPrettyPrint[A](methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testMethodPrettyPrint[A](methodName))

  @CrossMacro
  def testCallInstanceViaFold[A](instance: A)(methodName: String)(params: Int*): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testCallInstanceViaFold[A](instance)(methodName)(params))

  @CrossMacro
  def testCallConstructorViaFold[A](params: Int*): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testCallConstructorViaFold[A](params))

  @CrossMacro
  def testCallInstanceViaFoldF[A](instance: A)(methodName: String)(params: Int*): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testCallInstanceViaFoldF[A](instance)(methodName)(params))

  @CrossMacro
  def testCallInstanceViaFoldMissingArgs[A](instance: A)(methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testCallInstanceViaFoldMissingArgs[A](instance)(methodName))

  @CrossMacro
  def testAnnotationDestructuring[A]: Data = CrossMacroBundle[MethodsFixturesImpl](_.testAnnotationDestructuring[A])

  @CrossMacro
  def testTypeAnnotations[A]: Data = CrossMacroBundle[MethodsFixturesImpl](_.testTypeAnnotations[A])

  @CrossMacro
  def testTypeAnnotationsViaKnownReturning[A]: Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testTypeAnnotationsViaKnownReturning[A])

  @CrossMacro
  def testParameterAnnotations[A](methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testParameterAnnotations[A](methodName))

  @CrossMacro
  def testConstructorParameterAnnotations[A]: Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testConstructorParameterAnnotations[A])

  @CrossMacro
  def testAnnotationsOfType[A](methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testAnnotationsOfType[A](methodName))

  @CrossMacro
  def testAnnotationValueDecoded[A]: Data = CrossMacroBundle[MethodsFixturesImpl](_.testAnnotationValueDecoded[A])

  @CrossMacro
  def testFieldNamesFromAnnotations[A]: Data = CrossMacroBundle[MethodsFixturesImpl](_.testFieldNamesFromAnnotations[A])

  @CrossMacro
  def testSplicedAnnotationValue[A](methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testSplicedAnnotationValue[A](methodName))

  @CrossMacro
  def testDefaultValueOnGenericMethod[A](instance: A, methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testDefaultValueOnGenericMethod[A](instance, methodName))

  @CrossMacro
  def testFoldAnonymousInstanceMethod[A](instance: A, methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testFoldAnonymousInstanceMethod[A](instance, methodName))

  @CrossMacro
  def testGenericMethodChain[A, R, T](instance: A)(methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testGenericMethodChain[A, R, T](instance)(methodName))

  @CrossMacro
  def testGenericMethodChainApplyingConstructorOf[A, R, T](instance: A)(methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testGenericMethodChainApplyingConstructorOf[A, R, T](instance)(methodName))

  @CrossMacro
  def testGenericMethodChainApplyingCtor1Of[A, R](instance: A)(methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testGenericMethodChainApplyingCtor1Of[A, R](instance)(methodName))

  @CrossMacro
  def testMethodSignatures[A](methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testMethodSignatures[A](methodName))

  @CrossMacro
  def testConstructorSignatures[A]: Data = CrossMacroBundle[MethodsFixturesImpl](_.testConstructorSignatures[A])

  @CrossMacro
  def testMethodFlags[A](methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testMethodFlags[A](methodName))

  @CrossMacro
  def testConstructorFlags[A]: Data = CrossMacroBundle[MethodsFixturesImpl](_.testConstructorFlags[A])

  @CrossMacro
  def testMethodAccessorsAndArity[A](methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testMethodAccessorsAndArity[A](methodName))

  @CrossMacro
  def testMethodParameters[A](methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testMethodParameters[A](methodName))

  @CrossMacro
  def testConstructorParameters[A]: Data = CrossMacroBundle[MethodsFixturesImpl](_.testConstructorParameters[A])

  @CrossMacro
  def testChainWalk[A](instance: A)(methodName: String)(params: Int*): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testChainWalk[A](instance)(methodName)(params))

  @CrossMacro
  def testConstructorChainWalk[A](params: Int*): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testConstructorChainWalk[A](params))

  @CrossMacro
  def testBuildWithWrongArgumentTypes[A](instance: A)(methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testBuildWithWrongArgumentTypes[A](instance)(methodName))

  @CrossMacro
  def testFoldFEffects[A](instance: A)(methodName: String)(params: Int*): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testFoldFEffects[A](instance)(methodName)(params))

  @CrossMacro
  def testMethodListings[A]: Data = CrossMacroBundle[MethodsFixturesImpl](_.testMethodListings[A])

  @CrossMacro
  def testMethodSelect[A](names: String*): Data = CrossMacroBundle[MethodsFixturesImpl](_.testMethodSelect[A](names))

  @CrossMacro
  def testMethodSelectSorted[A](name: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testMethodSelectSorted[A](name))

  @CrossMacro
  def testMethodSelectAgrees[A]: Data = CrossMacroBundle[MethodsFixturesImpl](_.testMethodSelectAgrees[A])

  @CrossMacro
  def testMethodSelectToString[A]: Data = CrossMacroBundle[MethodsFixturesImpl](_.testMethodSelectToString[A])

  @CrossMacro
  def testHasMethodsNamed[A](names: String*): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testHasMethodsNamed[A](names))

  @CrossMacro
  def testAnnotationsReadFirst[A](name: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testAnnotationsReadFirst[A](name))

  // Called with Scala 3-only types and members (named tuples, exports, ...), so only by Scala 3 tests.
  @CrossMacro
  def testMethodAvailability[A](methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testMethodAvailability[A](methodName))

  @CrossMacro
  def testBuildNullaryMethodsNamed[A](instance: A, methodName: String): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testBuildNullaryMethodsNamed[A](instance, methodName))

  @CrossMacro
  def testCallWithReceiverAndX[A](instance: A, methodName: String, x: Double): String =
    CrossMacroBundle[MethodsFixturesImpl](_.testCallWithReceiverAndX[A](instance, methodName, x))

  @CrossMacro
  def testConstructNamedTuple[A]: Data = CrossMacroBundle[MethodsFixturesImpl](_.testConstructNamedTuple[A])

  @CrossMacro
  def testNamedTupleFieldExtraction[A](instance: A): Data =
    CrossMacroBundle[MethodsFixturesImpl](_.testNamedTupleFieldExtraction[A](instance))
}

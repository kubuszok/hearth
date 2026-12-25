package hearth
package typed

import hearth.data.Data

import scala.quoted.*

final private class ExprsFixtures(q: Quotes) extends MacroCommonsScala3(using q), ExprsFixturesImpl {

  // A throwable escaping a macro is not reported as a failed expansion: e.g. on `NoClassDefFoundError` the compiler
  // assumes the macro needs a class compiled in the same run, suspends the compilation unit and fails to compile it
  // later ("already defined"). Catching it here lets a test show what escaped.
  def testSemiEvalThrowable[A: Type](expr: Expr[A]): Expr[Data] = {
    val thrown =
      try {
        val _ = expr.semiEval
        "<nothing>"
      } catch {
        case thrown @ (_: LinkageError | _: Exception) => thrown.getClass.getName
      }
    Expr(Data.map("thrown" -> Data(thrown)))
  }

  private val IntType: Type[Int] = Type.of[Int]
  def testIArrayOneWayCodecs: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    def oneWay[A: ExprCodec](value: A): Data = {
      val encoded = Expr(value)
      Data.map(
        "encoded" -> Data(encoded.plainPrint)
      )
    }
    Expr(
      Data.map(
        "IArray[Int]" -> oneWay(IArray[Int](1))
      )
    )
  }
}

object ExprsFixtures {

  inline def testExprPrinters[A](inline expr: A): Data = ${ testExprPrintersImpl[A]('expr) }
  private def testExprPrintersImpl[A: Type](expr: Expr[A])(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testExprPrinters[A](expr)

  inline def testExprSummoning[A]: Data = ${ testExprSummoningImpl[A] }
  private def testExprSummoningImpl[A: Type](using q: Quotes): Expr[Data] = new ExprsFixtures(q).testExprSummoning[A]

  inline def testExprSummoningIgnoring[A, Companion](inline ignoredNames: String*): Data = ${
    testExprSummoningIgnoringImpl[A, Companion]('ignoredNames)
  }
  private def testExprSummoningIgnoringImpl[A: Type, Companion: Type](ignoredNames: Expr[Seq[String]])(using
      q: Quotes
  ): Expr[Data] =
    new ExprsFixtures(q).testExprSummoningIgnoring[A, Companion](ignoredNames)

  inline def testExprUpcasting[A, B](inline expr: A): Data = ${ testExprUpcastingImpl[A, B]('expr) }
  private def testExprUpcastingImpl[A: Type, B: Type](expr: Expr[A])(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testExprUpcasting[A, B](expr)

  inline def testEnumDispatch[From, To](inline from: From): To = ${ testEnumDispatchImpl[From, To]('from) }
  private def testEnumDispatchImpl[From: Type, To: Type](from: Expr[From])(using q: Quotes): Expr[To] =
    new ExprsFixtures(q).testEnumDispatch[From, To](from)

  inline def testSuppressUnused[A](inline expr: A): Unit = ${ testSuppressUnusedImpl[A]('expr) }
  private def testSuppressUnusedImpl[A: Type](expr: Expr[A])(using q: Quotes): Expr[Unit] =
    new ExprsFixtures(q).testSuppressUnused[A](expr)

  inline def testSemiEval[A](inline expr: A): Data = ${ testSemiEvalImpl[A]('expr) }
  private def testSemiEvalImpl[A: Type](expr: Expr[A])(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testSemiEval[A](expr)

  inline def testSummonViaUntypedRoundtrip[A]: Data = ${ testSummonViaUntypedRoundtripImpl[A] }
  private def testSummonViaUntypedRoundtripImpl[A: Type](using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testSummonViaUntypedRoundtrip[A]

  inline def testVarArgsElements[A](inline exprs: A*): Data = ${ testVarArgsElementsImpl[A]('exprs) }
  private def testVarArgsElementsImpl[A: Type](exprs: Expr[Seq[A]])(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testVarArgsElements[A](exprs)

  inline def testVarArgs[A](inline exprs: A*): Data = ${ testVarArgsImpl[A]('exprs) }
  private def testVarArgsImpl[A: Type](exprs: Expr[Seq[A]])(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testVarArgs[A](exprs)

  inline def testMatchCaseTypeMatch[A](inline expr: A): Data = ${ testMatchCaseTypeMatchImpl[A]('expr) }
  private def testMatchCaseTypeMatchImpl[A: Type](expr: Expr[A])(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testMatchCaseTypeMatch[A](expr)

  inline def testMatchOnWithNestedQuote[A](inline expr: A, inline suffix: String): String = ${
    testMatchOnWithNestedQuoteImpl[A]('expr, 'suffix)
  }
  private def testMatchOnWithNestedQuoteImpl[A: Type](expr: Expr[A], suffix: Expr[String])(using
      q: Quotes
  ): Expr[String] =
    new ExprsFixtures(q).testMatchOnWithNestedQuote[A](expr, suffix)

  inline def testMatchCaseEqValue[A](inline expr: A): Data = ${ testMatchCaseEqValueImpl[A]('expr) }
  private def testMatchCaseEqValueImpl[A: Type](expr: Expr[A])(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testMatchCaseEqValue[A](expr)

  inline def testMatchCaseEqValueSingleton[A]: Data = ${ testMatchCaseEqValueSingletonImpl[A] }
  private def testMatchCaseEqValueSingletonImpl[A: Type](using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testMatchCaseEqValueSingleton[A]

  inline def testSingletonOfTypes[A]: Data = ${ testSingletonOfTypesImpl[A] }
  private def testSingletonOfTypesImpl[A: Type](using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testSingletonOfTypes[A]

  inline def testChildrenSingletonOfTypes[A]: Data = ${ testChildrenSingletonOfTypesImpl[A] }
  private def testChildrenSingletonOfTypesImpl[A: Type](using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testChildrenSingletonOfTypes[A]

  inline def testSingletonOfExpr[A]: A = ${ testSingletonOfExprImpl[A] }
  private def testSingletonOfExprImpl[A: Type](using q: Quotes): Expr[A] =
    new ExprsFixtures(q).testSingletonOfExpr[A]

  inline def testChildrenSingletonOf[A]: Data = ${ testChildrenSingletonOfImpl[A] }
  private def testChildrenSingletonOfImpl[A: Type](using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testChildrenSingletonOf[A]

  inline def testMatchCaseEqValuePartition[A, B](inline expr: A): B = ${
    testMatchCaseEqValuePartitionImpl[A, B]('expr)
  }
  private def testMatchCaseEqValuePartitionImpl[A: Type, B: Type](expr: Expr[A])(using q: Quotes): Expr[B] =
    new ExprsFixtures(q).testMatchCaseEqValuePartition[A, B](expr)

  inline def testMatchCaseEqValueDirectStyle[A, B](inline expr: A): B = ${
    testMatchCaseEqValueDirectStyleImpl[A, B]('expr)
  }
  private def testMatchCaseEqValueDirectStyleImpl[A: Type, B: Type](expr: Expr[A])(using q: Quotes): Expr[B] =
    new ExprsFixtures(q).testMatchCaseEqValueDirectStyle[A, B](expr)

  inline def testMatchCasePartition[A, B](inline expr: A): B = ${ testMatchCasePartitionImpl[A, B]('expr) }
  private def testMatchCasePartitionImpl[A: Type, B: Type](expr: Expr[A])(using q: Quotes): Expr[B] =
    new ExprsFixtures(q).testMatchCasePartition[A, B](expr)

  inline def testMatchCaseTraverse[A, B](inline expr: A): B = ${ testMatchCaseTraverseImpl[A, B]('expr) }
  private def testMatchCaseTraverseImpl[A: Type, B: Type](expr: Expr[A])(using q: Quotes): Expr[B] =
    new ExprsFixtures(q).testMatchCaseTraverse[A, B](expr)

  inline def testValDefsOfType[A, B](inline value: A, inline widened: B): Data = ${
    testValDefsOfTypeImpl[A, B]('value, 'widened)
  }
  private def testValDefsOfTypeImpl[A: Type, B: Type](value: Expr[A], widened: Expr[B])(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefsOfType[A, B](value, widened)

  inline def testLambdasReturningType[A](inline value: A): Data = ${ testLambdasReturningTypeImpl[A]('value) }
  private def testLambdasReturningTypeImpl[A: Type](value: Expr[A])(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdasReturningType[A](value)

  inline def testVarOfLiteralTypeFromCodec: Data = ${ testVarOfLiteralTypeFromCodecImpl }
  private def testVarOfLiteralTypeFromCodecImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testVarOfLiteralTypeFromCodec

  inline def testQuotedLambdaWithValDefsInsideLambdaBuilder: Data = ${
    testQuotedLambdaWithValDefsInsideLambdaBuilderImpl
  }
  private def testQuotedLambdaWithValDefsInsideLambdaBuilderImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testQuotedLambdaWithValDefsInsideLambdaBuilder

  inline def testLambdaBuilderWithValDefsInsideSpliceOfQuotedLambda: Data = ${
    testLambdaBuilderWithValDefsInsideSpliceOfQuotedLambdaImpl
  }
  private def testLambdaBuilderWithValDefsInsideSpliceOfQuotedLambdaImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderWithValDefsInsideSpliceOfQuotedLambda

  inline def testMatchCaseChainInsideSpliceOfQuotedLambda: Data = ${ testMatchCaseChainInsideSpliceOfQuotedLambdaImpl }
  private def testMatchCaseChainInsideSpliceOfQuotedLambdaImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testMatchCaseChainInsideSpliceOfQuotedLambda

  inline def testValDefsInsideSpliceOfQuotedLambda: Data = ${ testValDefsInsideSpliceOfQuotedLambdaImpl }
  private def testValDefsInsideSpliceOfQuotedLambdaImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefsInsideSpliceOfQuotedLambda

  inline def testValDefsNextToQuotedValsInsideSpliceOfQuotedLambda: Data = ${
    testValDefsNextToQuotedValsInsideSpliceOfQuotedLambdaImpl
  }
  private def testValDefsNextToQuotedValsInsideSpliceOfQuotedLambdaImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefsNextToQuotedValsInsideSpliceOfQuotedLambda

  inline def testNestedValDefsInsideLambdaBuilder: Data = ${ testNestedValDefsInsideLambdaBuilderImpl }
  private def testNestedValDefsInsideLambdaBuilderImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testNestedValDefsInsideLambdaBuilder

  inline def testValDefsNextToQuotedValsInsideLambdaBuilder: Data = ${
    testValDefsNextToQuotedValsInsideLambdaBuilderImpl
  }
  private def testValDefsNextToQuotedValsInsideLambdaBuilderImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefsNextToQuotedValsInsideLambdaBuilder

  inline def testLambdaInsideValInsideQuotedLambda: Data = ${ testLambdaInsideValInsideQuotedLambdaImpl }
  private def testLambdaInsideValInsideQuotedLambdaImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaInsideValInsideQuotedLambda

  inline def testValDefsCreateAndUse: Data = ${ testValDefsCreateAndUseImpl }
  inline def testLazyValHoldersReading40(inline member: Int): Data = ${ testLazyValHoldersReading40Impl('member) }
  private def testLazyValHoldersReading40Impl(member: Expr[Int])(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLazyValHoldersReading(40, member)
  inline def testLazyValHoldersAroundStrictVals40: Data = ${ testLazyValHoldersAroundStrictVals40Impl }
  private def testLazyValHoldersAroundStrictVals40Impl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLazyValHoldersAroundStrictVals(40)
  inline def testLazyValHoldersAroundStrictVals300: Data = ${ testLazyValHoldersAroundStrictVals300Impl }
  private def testLazyValHoldersAroundStrictVals300Impl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLazyValHoldersAroundStrictVals(300)
  inline def testLazyValHolders10: Data = ${ testLazyValHolders10Impl }
  private def testLazyValHolders10Impl(using q: Quotes): Expr[Data] = new ExprsFixtures(q).testLazyValHolders(10)
  inline def testLazyValHolders40: Data = ${ testLazyValHolders40Impl }
  private def testLazyValHolders40Impl(using q: Quotes): Expr[Data] = new ExprsFixtures(q).testLazyValHolders(40)
  inline def testLazyValHolders300: Data = ${ testLazyValHolders300Impl }
  private def testLazyValHolders300Impl(using q: Quotes): Expr[Data] = new ExprsFixtures(q).testLazyValHolders(300)
  inline def testLazyValHoldersInLambda40: () => Int = ${ testLazyValHoldersInLambda40Impl }
  private def testLazyValHoldersInLambda40Impl(using q: Quotes): Expr[() => Int] =
    new ExprsFixtures(q).testLazyValHoldersInLambda(40)
  private def testValDefsCreateAndUseImpl(using q: Quotes): Expr[Data] = new ExprsFixtures(q).testValDefsCreateAndUse

  inline def testValDefsInsideQuotedLambda: Data = ${ testValDefsInsideQuotedLambdaImpl }
  private def testValDefsInsideQuotedLambdaImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefsInsideQuotedLambda

  inline def testValDefsVarInWhileLoop: Data = ${ testValDefsVarInWhileLoopImpl }
  private def testValDefsVarInWhileLoopImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefsVarInWhileLoop

  inline def testValDefsPartitionAndClose[A, B](inline expr: A): B = ${
    testValDefsPartitionAndCloseImpl[A, B]('expr)
  }
  private def testValDefsPartitionAndCloseImpl[A: Type, B: Type](expr: Expr[A])(using q: Quotes): Expr[B] =
    new ExprsFixtures(q).testValDefsPartitionAndClose[A, B](expr)

  inline def testValDefsTraverseAndClose[A, B](inline expr: A): B = ${
    testValDefsTraverseAndCloseImpl[A, B]('expr)
  }
  private def testValDefsTraverseAndCloseImpl[A: Type, B: Type](expr: Expr[A])(using q: Quotes): Expr[B] =
    new ExprsFixtures(q).testValDefsTraverseAndClose[A, B](expr)

  inline def testValDefsMap2DoesNotDoubleCreate: Data = ${ testValDefsMap2DoesNotDoubleCreateImpl }
  private def testValDefsMap2DoesNotDoubleCreateImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefsMap2DoesNotDoubleCreate

  inline def testValDefBuilderCreateAndUse: Data = ${ testValDefBuilderCreateAndUseImpl }
  private def testValDefBuilderCreateAndUseImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderCreateAndUse

  inline def testValDefBuilderPartitionAndClose[A, B](inline expr: A): B = ${
    testValDefBuilderPartitionAndCloseImpl[A, B]('expr)
  }
  private def testValDefBuilderPartitionAndCloseImpl[A: Type, B: Type](expr: Expr[A])(using q: Quotes): Expr[B] =
    new ExprsFixtures(q).testValDefBuilderPartitionAndClose[A, B](expr)

  inline def testValDefBuilderTraverseAndClose[A, B](inline expr: A): B = ${
    testValDefBuilderTraverseAndCloseImpl[A, B]('expr)
  }
  private def testValDefBuilderTraverseAndCloseImpl[A: Type, B: Type](expr: Expr[A])(using q: Quotes): Expr[B] =
    new ExprsFixtures(q).testValDefBuilderTraverseAndClose[A, B](expr)

  inline def testValDefBuilderBuildCachedAndUse: Data = ${ testValDefBuilderBuildCachedAndUseImpl }
  private def testValDefBuilderBuildCachedAndUseImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderBuildCachedAndUse

  inline def testValDefBuilderBuildCachedVarGetterSetter: Data = ${ testValDefBuilderBuildCachedVarGetterSetterImpl }
  private def testValDefBuilderBuildCachedVarGetterSetterImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderBuildCachedVarGetterSetter

  inline def testLambdaBuilderOfNAndBuild: Data = ${ testLambdaBuilderOfNAndBuildImpl }
  private def testLambdaBuilderOfNAndBuildImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOfNAndBuild

  inline def testLambdaBuilderBuildWith: Data = ${ testLambdaBuilderBuildWithImpl }
  private def testLambdaBuilderBuildWithImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderBuildWith

  inline def testLambdaBuilderPartition[A](inline expr: A): Data = ${ testLambdaBuilderPartitionImpl[A]('expr) }
  private def testLambdaBuilderPartitionImpl[A: Type](expr: Expr[A])(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderPartition[A](expr)

  inline def testLambdaBuilderTraverse[A](inline expr: A): Data = ${ testLambdaBuilderTraverseImpl[A]('expr) }
  private def testLambdaBuilderTraverseImpl[A: Type](expr: Expr[A])(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderTraverse[A](expr)

  inline def testLambdaBuilderOf1ScopeIssue: Data = ${ testLambdaBuilderOf1ScopeIssueImpl }
  private def testLambdaBuilderOf1ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf1ScopeIssue

  inline def testLambdaBuilderOf2ScopeIssue: Data = ${ testLambdaBuilderOf2ScopeIssueImpl }
  private def testLambdaBuilderOf2ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf2ScopeIssue

  inline def testLambdaBuilderOf3ScopeIssue: Data = ${ testLambdaBuilderOf3ScopeIssueImpl }
  private def testLambdaBuilderOf3ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf3ScopeIssue

  inline def testLambdaBuilderOf4ScopeIssue: Data = ${ testLambdaBuilderOf4ScopeIssueImpl }
  private def testLambdaBuilderOf4ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf4ScopeIssue

  inline def testLambdaBuilderOf5ScopeIssue: Data = ${ testLambdaBuilderOf5ScopeIssueImpl }
  private def testLambdaBuilderOf5ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf5ScopeIssue

  inline def testLambdaBuilderOf6ScopeIssue: Data = ${ testLambdaBuilderOf6ScopeIssueImpl }
  private def testLambdaBuilderOf6ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf6ScopeIssue

  inline def testLambdaBuilderOf7ScopeIssue: Data = ${ testLambdaBuilderOf7ScopeIssueImpl }
  private def testLambdaBuilderOf7ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf7ScopeIssue

  inline def testLambdaBuilderOf8ScopeIssue: Data = ${ testLambdaBuilderOf8ScopeIssueImpl }
  private def testLambdaBuilderOf8ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf8ScopeIssue

  inline def testLambdaBuilderOf9ScopeIssue: Data = ${ testLambdaBuilderOf9ScopeIssueImpl }
  private def testLambdaBuilderOf9ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf9ScopeIssue

  inline def testLambdaBuilderOf10ScopeIssue: Data = ${ testLambdaBuilderOf10ScopeIssueImpl }
  private def testLambdaBuilderOf10ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf10ScopeIssue

  inline def testLambdaBuilderOf11ScopeIssue: Data = ${ testLambdaBuilderOf11ScopeIssueImpl }
  private def testLambdaBuilderOf11ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf11ScopeIssue

  inline def testLambdaBuilderOf12ScopeIssue: Data = ${ testLambdaBuilderOf12ScopeIssueImpl }
  private def testLambdaBuilderOf12ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf12ScopeIssue

  inline def testLambdaBuilderOf13ScopeIssue: Data = ${ testLambdaBuilderOf13ScopeIssueImpl }
  private def testLambdaBuilderOf13ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf13ScopeIssue

  inline def testLambdaBuilderOf14ScopeIssue: Data = ${ testLambdaBuilderOf14ScopeIssueImpl }
  private def testLambdaBuilderOf14ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf14ScopeIssue

  inline def testLambdaBuilderOf15ScopeIssue: Data = ${ testLambdaBuilderOf15ScopeIssueImpl }
  private def testLambdaBuilderOf15ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf15ScopeIssue

  inline def testLambdaBuilderOf16ScopeIssue: Data = ${ testLambdaBuilderOf16ScopeIssueImpl }
  private def testLambdaBuilderOf16ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf16ScopeIssue

  inline def testLambdaBuilderOf17ScopeIssue: Data = ${ testLambdaBuilderOf17ScopeIssueImpl }
  private def testLambdaBuilderOf17ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf17ScopeIssue

  inline def testLambdaBuilderOf18ScopeIssue: Data = ${ testLambdaBuilderOf18ScopeIssueImpl }
  private def testLambdaBuilderOf18ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf18ScopeIssue

  inline def testLambdaBuilderOf19ScopeIssue: Data = ${ testLambdaBuilderOf19ScopeIssueImpl }
  private def testLambdaBuilderOf19ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf19ScopeIssue

  inline def testLambdaBuilderOf20ScopeIssue: Data = ${ testLambdaBuilderOf20ScopeIssueImpl }
  private def testLambdaBuilderOf20ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf20ScopeIssue

  inline def testLambdaBuilderOf21ScopeIssue: Data = ${ testLambdaBuilderOf21ScopeIssueImpl }
  private def testLambdaBuilderOf21ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf21ScopeIssue

  inline def testLambdaBuilderOf22ScopeIssue: Data = ${ testLambdaBuilderOf22ScopeIssueImpl }
  private def testLambdaBuilderOf22ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderOf22ScopeIssue

  inline def testValDefBuilderOfValScopeIssue: Data = ${ testValDefBuilderOfValScopeIssueImpl }
  private def testValDefBuilderOfValScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfValScopeIssue

  inline def testValDefBuilderOfVarScopeIssue: Data = ${ testValDefBuilderOfVarScopeIssueImpl }
  private def testValDefBuilderOfVarScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfVarScopeIssue

  inline def testValDefBuilderOfLazyScopeIssue: Data = ${ testValDefBuilderOfLazyScopeIssueImpl }
  private def testValDefBuilderOfLazyScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfLazyScopeIssue

  inline def testValDefBuilderOfDef0ScopeIssue: Data = ${ testValDefBuilderOfDef0ScopeIssueImpl }
  private def testValDefBuilderOfDef0ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef0ScopeIssue

  inline def testValDefBuilderOfDef1ScopeIssue: Data = ${ testValDefBuilderOfDef1ScopeIssueImpl }
  private def testValDefBuilderOfDef1ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef1ScopeIssue

  inline def testValDefBuilderOfDef2ScopeIssue: Data = ${ testValDefBuilderOfDef2ScopeIssueImpl }
  private def testValDefBuilderOfDef2ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef2ScopeIssue

  inline def testValDefBuilderOfDef3ScopeIssue: Data = ${ testValDefBuilderOfDef3ScopeIssueImpl }
  private def testValDefBuilderOfDef3ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef3ScopeIssue

  inline def testValDefBuilderOfDef4ScopeIssue: Data = ${ testValDefBuilderOfDef4ScopeIssueImpl }
  private def testValDefBuilderOfDef4ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef4ScopeIssue

  inline def testValDefBuilderOfDef5ScopeIssue: Data = ${ testValDefBuilderOfDef5ScopeIssueImpl }
  private def testValDefBuilderOfDef5ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef5ScopeIssue

  inline def testValDefBuilderOfDef6ScopeIssue: Data = ${ testValDefBuilderOfDef6ScopeIssueImpl }
  private def testValDefBuilderOfDef6ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef6ScopeIssue

  inline def testValDefBuilderOfDef7ScopeIssue: Data = ${ testValDefBuilderOfDef7ScopeIssueImpl }
  private def testValDefBuilderOfDef7ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef7ScopeIssue

  inline def testValDefBuilderOfDef8ScopeIssue: Data = ${ testValDefBuilderOfDef8ScopeIssueImpl }
  private def testValDefBuilderOfDef8ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef8ScopeIssue

  inline def testValDefBuilderOfDef9ScopeIssue: Data = ${ testValDefBuilderOfDef9ScopeIssueImpl }
  private def testValDefBuilderOfDef9ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef9ScopeIssue

  inline def testValDefBuilderOfDef10ScopeIssue: Data = ${ testValDefBuilderOfDef10ScopeIssueImpl }
  private def testValDefBuilderOfDef10ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef10ScopeIssue

  inline def testValDefBuilderOfDef11ScopeIssue: Data = ${ testValDefBuilderOfDef11ScopeIssueImpl }
  private def testValDefBuilderOfDef11ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef11ScopeIssue

  inline def testValDefBuilderOfDef12ScopeIssue: Data = ${ testValDefBuilderOfDef12ScopeIssueImpl }
  private def testValDefBuilderOfDef12ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef12ScopeIssue

  inline def testValDefBuilderOfDef13ScopeIssue: Data = ${ testValDefBuilderOfDef13ScopeIssueImpl }
  private def testValDefBuilderOfDef13ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef13ScopeIssue

  inline def testValDefBuilderOfDef14ScopeIssue: Data = ${ testValDefBuilderOfDef14ScopeIssueImpl }
  private def testValDefBuilderOfDef14ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef14ScopeIssue

  inline def testValDefBuilderOfDef15ScopeIssue: Data = ${ testValDefBuilderOfDef15ScopeIssueImpl }
  private def testValDefBuilderOfDef15ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef15ScopeIssue

  inline def testValDefBuilderOfDef16ScopeIssue: Data = ${ testValDefBuilderOfDef16ScopeIssueImpl }
  private def testValDefBuilderOfDef16ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef16ScopeIssue

  inline def testValDefBuilderOfDef17ScopeIssue: Data = ${ testValDefBuilderOfDef17ScopeIssueImpl }
  private def testValDefBuilderOfDef17ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef17ScopeIssue

  inline def testValDefBuilderOfDef18ScopeIssue: Data = ${ testValDefBuilderOfDef18ScopeIssueImpl }
  private def testValDefBuilderOfDef18ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef18ScopeIssue

  inline def testValDefBuilderOfDef19ScopeIssue: Data = ${ testValDefBuilderOfDef19ScopeIssueImpl }
  private def testValDefBuilderOfDef19ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef19ScopeIssue

  inline def testValDefBuilderOfDef20ScopeIssue: Data = ${ testValDefBuilderOfDef20ScopeIssueImpl }
  private def testValDefBuilderOfDef20ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef20ScopeIssue

  inline def testValDefBuilderOfDef21ScopeIssue: Data = ${ testValDefBuilderOfDef21ScopeIssueImpl }
  private def testValDefBuilderOfDef21ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef21ScopeIssue

  inline def testValDefBuilderOfDef22ScopeIssue: Data = ${ testValDefBuilderOfDef22ScopeIssueImpl }
  private def testValDefBuilderOfDef22ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testValDefBuilderOfDef22ScopeIssue

  inline def testMatchCaseDirectStyle[A, B](inline expr: A): B = ${ testMatchCaseDirectStyleImpl[A, B]('expr) }
  private def testMatchCaseDirectStyleImpl[A: Type, B: Type](expr: Expr[A])(using q: Quotes): Expr[B] =
    new ExprsFixtures(q).testMatchCaseDirectStyle[A, B](expr)

  inline def testValDefsDirectStyleAndClose[A, B](inline expr: A): B = ${
    testValDefsDirectStyleAndCloseImpl[A, B]('expr)
  }
  private def testValDefsDirectStyleAndCloseImpl[A: Type, B: Type](expr: Expr[A])(using q: Quotes): Expr[B] =
    new ExprsFixtures(q).testValDefsDirectStyleAndClose[A, B](expr)

  inline def testValDefBuilderDirectStyleAndClose[A, B](inline expr: A): B = ${
    testValDefBuilderDirectStyleAndCloseImpl[A, B]('expr)
  }
  private def testValDefBuilderDirectStyleAndCloseImpl[A: Type, B: Type](expr: Expr[A])(using q: Quotes): Expr[B] =
    new ExprsFixtures(q).testValDefBuilderDirectStyleAndClose[A, B](expr)

  inline def testMatchCaseDirectStyleScope[A, B](inline expr: A): B = ${
    testMatchCaseDirectStyleScopeImpl[A, B]('expr)
  }
  private def testMatchCaseDirectStyleScopeImpl[A: Type, B: Type](expr: Expr[A])(using q: Quotes): Expr[B] =
    new ExprsFixtures(q).testMatchCaseDirectStyleScope[A, B](expr)

  inline def testDirectStyleScopeInsideSplice[A](inline expr: A): Data = ${
    testDirectStyleScopeInsideSpliceImpl[A]('expr)
  }
  private def testDirectStyleScopeInsideSpliceImpl[A: Type](expr: Expr[A])(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testDirectStyleScopeInsideSplice[A](expr)

  inline def testLambdaBuilderDirectStyle[A](inline expr: A): Data = ${ testLambdaBuilderDirectStyleImpl[A]('expr) }
  private def testLambdaBuilderDirectStyleImpl[A: Type](expr: Expr[A])(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testLambdaBuilderDirectStyle[A](expr)

  inline def testBidirectionalCodecs: Data = ${ testBidirectionalCodecsImpl }
  private def testBidirectionalCodecsImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testBidirectionalCodecs

  inline def testVersionCodecsRoundtrip: Data = ${ testVersionCodecsRoundtripImpl }
  private def testVersionCodecsRoundtripImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testVersionCodecsRoundtrip

  inline def testSemiEvalThrowable[A](inline expr: A): Data = ${ testSemiEvalThrowableImpl[A]('expr) }
  private def testSemiEvalThrowableImpl[A: Type](expr: Expr[A])(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testSemiEvalThrowable[A](expr)

  inline def testIArrayOneWayCodecs: Data = ${ testIArrayOneWayCodecsImpl }
  private def testIArrayOneWayCodecsImpl(using q: Quotes): Expr[Data] =
    new ExprsFixtures(q).testIArrayOneWayCodecs
}

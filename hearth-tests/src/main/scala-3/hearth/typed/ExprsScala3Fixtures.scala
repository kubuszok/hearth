package hearth
package typed

import hearth.data.Data
import hearth.fp.effect.MIO
import hearth.fp.instances.*
import hearth.fp.syntax.*

import scala.quoted.*

/** Unlike cross-quotes ([[Expr.quote]] and [[Expr.splice]]), native Scala 3 `'{...}` and `${...}` don't manage the
  * [[Quotes]] context for us, so building with [[LambdaBuilder]] and [[ValDefBuilder]] inside them needs explicit
  * [[passQuotes]] and [[withQuotes]] calls.
  */
// format: off
final private class ExprsScala3Fixtures(q: Quotes) extends MacroCommonsScala3(using q) {

  // Cannot use Type[Int] in any annotations (parameter types, local vals) in scala-3 source files because the
  // cross-quotes plugin transforms these into self-referencing code, causing infinite loop errors.
  // Instead, pass the type as Any and cast to the expected type within a helper that delegates to a method
  // accepting Type[Int] implicitly in the shared source.

  private inline def withIntType[A](thunk: Type[Int] ?=> A): A =
    thunk(using Type.of[Int])

  def testLambdaBuilderOf1ScopeIssue: Expr[Data] = {
    def lambda: Expr[Int => Int] = withQuotes {
      '{
        val x: Int => Int = ${ passQuotes {
          withIntType {
            MIO
              .scoped { runSafe =>
                runSafe {
                  LambdaBuilder
                    .of1[Int]("a")
                    .traverse[MIO, Expr[Int]] { a =>
                      MIO.pure(Expr.quote(Expr.splice(a) + 1))
                    }
                    .map(_.build[Int])
                }
              }
              .unsafe.runSync._2.fold(es => throw es.head, identity)
          }
        } }
        x
      }
    }
    withQuotes{'{ Data(${ passQuotes{lambda} }(2)) }}
  }

  def testLambdaBuilderOf2ScopeIssue: Expr[Data] = {
    def lambda: Expr[(Int, Int) => Int] = withQuotes {
      '{
        val x: (Int, Int) => Int = ${ passQuotes {
          withIntType {
            MIO
              .scoped { runSafe =>
                runSafe {
                  LambdaBuilder
                    .of2[Int, Int]("a", "b")
                    .traverse[MIO, Expr[Int]] { case ((a, b)) =>
                      MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) + 1))
                    }
                    .map(_.build[Int])
                }
              }
              .unsafe.runSync._2.fold(es => throw es.head, identity)
          }
        } }
        x
      }
    }
    withQuotes{'{ Data(${ passQuotes{lambda} }(2, 3)) }}
  }

  def testLambdaBuilderOf3ScopeIssue: Expr[Data] = {
    def lambda: Expr[(Int, Int, Int) => Int] = withQuotes {
      '{
        val x: (Int, Int, Int) => Int = ${ passQuotes {
          withIntType {
            MIO
              .scoped { runSafe =>
                runSafe {
                  LambdaBuilder
                    .of3[Int, Int, Int]("a", "b", "c")
                    .traverse[MIO, Expr[Int]] { case ((a, b, c)) =>
                      MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) + 1))
                    }
                    .map(_.build[Int])
                }
              }
              .unsafe.runSync._2.fold(es => throw es.head, identity)
          }
        } }
        x
      }
    }
    withQuotes{'{ Data(${ passQuotes{lambda} }(2, 3, 5)) }}
  }

  def testValDefBuilderOfValScopeIssue: Expr[Data] = {
    def result: Expr[Int] = withQuotes {
      '{
        val x: Int = ${ passQuotes {
          withIntType {
            MIO
              .scoped { runSafe =>
                runSafe {
                  ValDefBuilder
                    .ofVal[Int]("v")
                    .traverse[MIO, Expr[Int]] { _ =>
                      MIO.pure(Expr.quote(42))
                    }
                    .map(_.build.close)
                }
              }
              .unsafe.runSync._2.fold(es => throw es.head, identity)
          }
        } }
        x
      }
    }
    withQuotes{'{ Data(${ passQuotes{result} }) }}
  }

  def testValDefBuilderOfVarScopeIssue: Expr[Data] = {
    def result: Expr[Int] = withQuotes {
      '{
        val x: Int = ${ passQuotes {
          withIntType {
            MIO
              .scoped { runSafe =>
                runSafe {
                  ValDefBuilder
                    .ofVar[Int]("v")
                    .traverse[MIO, Expr[Int]] { _ =>
                      MIO.pure(Expr.quote(42))
                    }
                    .map(_.build.close)
                }
              }
              .unsafe.runSync._2.fold(es => throw es.head, identity)
          }
        } }
        x
      }
    }
    withQuotes{'{ Data(${ passQuotes{result} }) }}
  }

  private def semiEvalToData(result: Either[hearth.fp.data.NonEmptyVector[String], Any]): Data =
    result match {
      case Right(value) =>
        Data.map(
          "status" -> Data("success"),
          "value" -> Data(if (value == null) "null" else value.toString),
          "class" -> Data(if (value == null) "null" else value.getClass.getName)
        )
      case Left(errors) =>
        Data.map(
          "status" -> Data("failure"),
          "errors" -> Data(errors.toList.map(Data(_)))
        )
    }

  def testSemiEvalIsInstanceOfTrue: Expr[Data] = {
    import quotes.reflect.*
    val tree = TypeApply(
      Select.unique(Literal(StringConstant("hello")), "isInstanceOf"),
      List(TypeTree.of[String])
    )
    Expr(semiEvalToData(tree.asExprOf[Boolean].semiEval))
  }

  def testSemiEvalIsInstanceOfFalse: Expr[Data] = {
    import quotes.reflect.*
    val tree = TypeApply(
      Select.unique(Literal(IntConstant(42)), "isInstanceOf"),
      List(TypeTree.of[String])
    )
    Expr(semiEvalToData(tree.asExprOf[Boolean].semiEval))
  }

  def testSemiEvalIsInstanceOfSupertype: Expr[Data] = {
    import quotes.reflect.*
    val tree = TypeApply(
      Select.unique(Literal(StringConstant("hello")), "isInstanceOf"),
      List(TypeTree.of[AnyRef])
    )
    Expr(semiEvalToData(tree.asExprOf[Boolean].semiEval))
  }

  def testSemiEvalAsInstanceOf: Expr[Data] = {
    import quotes.reflect.*
    val tree = TypeApply(
      Select.unique(Literal(IntConstant(42)), "asInstanceOf"),
      List(TypeTree.of[Any])
    )
    Expr(semiEvalToData(tree.asExprOf[Any].semiEval))
  }

  def testSemiEvalValueOf: Expr[Data] = {
    import quotes.reflect.*
    val valueOfExpr = Apply(
      TypeApply(
        Select(New(TypeTree.of[ValueOf[42]]), TypeRepr.of[ValueOf[42]].typeSymbol.primaryConstructor),
        List(TypeTree.of[42])
      ),
      List(Literal(IntConstant(42)))
    ).asExprOf[ValueOf[42]]
    val result = valueOfExpr.semiEval match {
      case Right(value) =>
        Data.map(
          "status" -> Data("success"),
          "value" -> Data(value.toString),
          "class" -> Data(value.getClass.getName)
        )
      case Left(errors) =>
        Data.map(
          "status" -> Data("failure"),
          "errors" -> Data(errors.toList.map(Data(_)))
        )
    }
    Expr(result)
  }

  def testValDefBuilderOfLazyScopeIssue: Expr[Data] = {
    def result: Expr[Int] = withQuotes {
      '{
        val x: Int = ${ passQuotes {
          withIntType {
            MIO
              .scoped { runSafe =>
                runSafe {
                  ValDefBuilder
                    .ofLazy[Int]("v")
                    .traverse[MIO, Expr[Int]] { _ =>
                      MIO.pure(Expr.quote(42))
                    }
                    .map(_.build.close)
                }
              }
              .unsafe.runSync._2.fold(es => throw es.head, identity)
          }
        } }
        x
      }
    }
    withQuotes{'{ Data(${ passQuotes{result} }) }}
  }

  def testValDefBuilderOfDef0ScopeIssue: Expr[Data] = {
    def result: Expr[Int] = withQuotes {
      '{
        val x: Int = ${ passQuotes {
          withIntType {
            MIO
              .scoped { runSafe =>
                runSafe {
                  ValDefBuilder
                    .ofDef0[Int]("d")
                    .traverse[MIO, Expr[Int]] { _ =>
                      MIO.pure(Expr.quote(42))
                    }
                    .map(_.build.close)
                }
              }
              .unsafe.runSync._2.fold(es => throw es.head, identity)
          }
        } }
        x
      }
    }
    withQuotes{'{ Data(${ passQuotes{result} }) }}
  }

  def testValDefBuilderOfDef1ScopeIssue: Expr[Data] = {
    def result: Expr[Int] = withQuotes {
      '{
        val x: Int = ${ passQuotes {
          withIntType {
            MIO
              .scoped { runSafe =>
                runSafe {
                  ValDefBuilder
                    .ofDef1[Int, Int]("d", "a")
                    .traverse[MIO, Expr[Int]] { case (_, a) =>
                      MIO.pure(Expr.quote(Expr.splice(a) + 1))
                    }
                    .map(_.build.use(_(Expr.quote(2))))
                }
              }
              .unsafe.runSync._2.fold(es => throw es.head, identity)
          }
        } }
        x
      }
    }
    withQuotes{'{ Data(${ passQuotes{result} }) }}
  }

  def semiEvalParts(sc: Expr[StringContext]): Expr[Data] =
    Expr(sc.semiEval match {
      case Right(context) => Data(context.parts.mkString("|"))
      case Left(errors)   => Environment.reportErrorAndAbort(errors.toList.mkString(", "))
    })

  // `Expr.unapply` of Hearth, which uses its `ExprCodec`, not the `value` extension of `scala.quoted.Quotes`.
  def valueParts(sc: Expr[StringContext]): Expr[Data] =
    Expr(Data(Expr.unapply(sc).fold("<none>")(_.parts.mkString("|"))))
}
// format: on

object ExprsScala3Fixtures {

  inline def testLambdaBuilderOf1ScopeIssue: Data = ${ testLambdaBuilderOf1ScopeIssueImpl }
  private def testLambdaBuilderOf1ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsScala3Fixtures(q).testLambdaBuilderOf1ScopeIssue

  inline def testLambdaBuilderOf2ScopeIssue: Data = ${ testLambdaBuilderOf2ScopeIssueImpl }
  private def testLambdaBuilderOf2ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsScala3Fixtures(q).testLambdaBuilderOf2ScopeIssue

  inline def testLambdaBuilderOf3ScopeIssue: Data = ${ testLambdaBuilderOf3ScopeIssueImpl }
  private def testLambdaBuilderOf3ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsScala3Fixtures(q).testLambdaBuilderOf3ScopeIssue

  inline def testValDefBuilderOfValScopeIssue: Data = ${ testValDefBuilderOfValScopeIssueImpl }
  private def testValDefBuilderOfValScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsScala3Fixtures(q).testValDefBuilderOfValScopeIssue

  inline def testValDefBuilderOfVarScopeIssue: Data = ${ testValDefBuilderOfVarScopeIssueImpl }
  private def testValDefBuilderOfVarScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsScala3Fixtures(q).testValDefBuilderOfVarScopeIssue

  inline def testSemiEvalIsInstanceOfTrue: Data = ${ testSemiEvalIsInstanceOfTrueImpl }
  private def testSemiEvalIsInstanceOfTrueImpl(using q: Quotes): Expr[Data] =
    new ExprsScala3Fixtures(q).testSemiEvalIsInstanceOfTrue

  inline def testSemiEvalIsInstanceOfFalse: Data = ${ testSemiEvalIsInstanceOfFalseImpl }
  private def testSemiEvalIsInstanceOfFalseImpl(using q: Quotes): Expr[Data] =
    new ExprsScala3Fixtures(q).testSemiEvalIsInstanceOfFalse

  inline def testSemiEvalIsInstanceOfSupertype: Data = ${ testSemiEvalIsInstanceOfSupertypeImpl }
  private def testSemiEvalIsInstanceOfSupertypeImpl(using q: Quotes): Expr[Data] =
    new ExprsScala3Fixtures(q).testSemiEvalIsInstanceOfSupertype

  inline def testSemiEvalAsInstanceOf: Data = ${ testSemiEvalAsInstanceOfImpl }
  private def testSemiEvalAsInstanceOfImpl(using q: Quotes): Expr[Data] =
    new ExprsScala3Fixtures(q).testSemiEvalAsInstanceOf

  inline def testSemiEvalValueOf: Data = ${ testSemiEvalValueOfImpl }
  private def testSemiEvalValueOfImpl(using q: Quotes): Expr[Data] =
    new ExprsScala3Fixtures(q).testSemiEvalValueOf

  inline def testValDefBuilderOfLazyScopeIssue: Data = ${ testValDefBuilderOfLazyScopeIssueImpl }
  private def testValDefBuilderOfLazyScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsScala3Fixtures(q).testValDefBuilderOfLazyScopeIssue

  inline def testValDefBuilderOfDef0ScopeIssue: Data = ${ testValDefBuilderOfDef0ScopeIssueImpl }
  private def testValDefBuilderOfDef0ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsScala3Fixtures(q).testValDefBuilderOfDef0ScopeIssue

  inline def testValDefBuilderOfDef1ScopeIssue: Data = ${ testValDefBuilderOfDef1ScopeIssueImpl }
  private def testValDefBuilderOfDef1ScopeIssueImpl(using q: Quotes): Expr[Data] =
    new ExprsScala3Fixtures(q).testValDefBuilderOfDef1ScopeIssue

  // The receiver of an inline extension method reaches the macro as a reference to the proxy val binding it.
  extension (sc: StringContext) {
    inline def semiEvalParts(@scala.annotation.unused args: Any*): Data = ${ semiEvalPartsImpl('sc) }
    inline def valueParts(@scala.annotation.unused args: Any*): Data = ${ valuePartsImpl('sc) }
  }
  private def semiEvalPartsImpl(sc: Expr[StringContext])(using q: Quotes): Expr[Data] =
    new ExprsScala3Fixtures(q).semiEvalParts(sc)
  private def valuePartsImpl(sc: Expr[StringContext])(using q: Quotes): Expr[Data] =
    new ExprsScala3Fixtures(q).valueParts(sc)
}

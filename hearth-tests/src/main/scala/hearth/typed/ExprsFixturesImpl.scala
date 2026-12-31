package hearth
package typed

import hearth.data.Data
import hearth.fp.effect.MIO
import hearth.fp.instances.*
import hearth.fp.syntax.*

import scala.util.control.NonFatal

@CrossMacroBundle
trait ExprsFixturesImpl { this: MacroCommons =>

  private val stringTypeEF: Type[String] = Type.of[String]

  def testExprPrinters[A: Type](expr: Expr[A]): Expr[Data] = Expr(
    Data.map(
      "Expr.plainPrint" -> Data(expr.plainPrint),
      "Expr.prettyPrint" -> Data(removeAnsiColors((expr.prettyPrint))),
      "Expr.plainAST" -> Data(expr.plainAST),
      "Expr.prettyAST" -> Data(removeAnsiColors((expr.prettyAST)))
    )
  )

  def testExprSummoning[A: Type]: Expr[Data] = Expr(
    Data.map(
      "Expr.summonImplicit" -> Data(
        Expr
          .summonImplicit[A]
          .toEither
          .fold(error => "<failed to summon: " + removeAnsiColors(error) + ">", _.plainPrint)
      )
    )
  )

  def testExprSummoningIgnoring[A: Type, Companion: Type](ignoredNames: VarArgs[String]): Expr[Data] = {
    val shouldBeIgnored = ignoredNames.toList.collect { case Expr(name) =>
      name
    }.toSet
    val ignoredMethods = Type[Companion].methods.collect {
      case method if shouldBeIgnored(method.name) => method.asUntyped
    }.toSeq
    Expr(
      Data.map(
        "Expr.summonImplicitIgnoring" -> Data(
          Expr
            .summonImplicitIgnoring[A](ignoredMethods*)
            .toEither
            .fold(error => "<failed to summon: " + removeAnsiColors(error) + ">", _.plainPrint)
        )
      )
    )
  }

  def testExprUpcasting[A: Type, B: Type](expr: Expr[A]): Expr[Data] = Expr(
    Data.map(
      "Expr.upcast" -> Data(scala.util.Try(Expr.upcast[A, B](expr)).toOption.fold("<failed to upcast>")(_.plainPrint))
    )
  )

  def testSuppressUnused[A: Type](expr: Expr[A]): Expr[Unit] =
    expr.suppressUnused

  def testSemiEval[A: Type](expr: Expr[A]): Expr[Data] = {
    val result = expr.semiEval match {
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
    Expr(result)
  }

  def testSummonViaUntypedRoundtrip[A: Type]: Expr[Data] = {
    val preferenceCtor = Type.Ctor1.of[hearth.examples.expr_codecs.Preference]

    val directResult = {
      implicit val prefType: Type[hearth.examples.expr_codecs.Preference[A]] = preferenceCtor[A]
      Expr.summonImplicit[hearth.examples.expr_codecs.Preference[A]].isDefined
    }

    val fromTypedResult = {
      val untypedA: UntypedType = UntypedType.fromTyped[A]
      val existential = UntypedType.as_??(untypedA)
      import existential.Underlying as RoundTripped
      implicit val prefType: Type[hearth.examples.expr_codecs.Preference[RoundTripped]] = preferenceCtor[RoundTripped]
      Expr.summonImplicit[hearth.examples.expr_codecs.Preference[RoundTripped]].isDefined
    }

    val fromClassResult = {
      val fromClass = UntypedType.fromClass(classOf[hearth.examples.expr_codecs.ServerConfig])
      val existential = UntypedType.as_??(fromClass)
      import existential.Underlying as FromClass
      implicit val prefType: Type[hearth.examples.expr_codecs.Preference[FromClass]] = preferenceCtor[FromClass]
      Expr.summonImplicit[hearth.examples.expr_codecs.Preference[FromClass]].isDefined
    }

    val summonByTypeResult = {
      val ctorUntyped = preferenceCtor.asUntyped
      val argUntyped = UntypedType.fromClass(classOf[hearth.examples.expr_codecs.ServerConfig])
      val appliedType = ctorUntyped.applyTypeArgs(List(argUntyped))
      Expr.summonImplicitByType(appliedType).isDefined
    }

    Expr(
      Data.map(
        "direct" -> Data(directResult),
        "fromTyped" -> Data(fromTypedResult),
        "fromClass" -> Data(fromClassResult),
        "summonByType" -> Data(summonByTypeResult)
      )
    )
  }

  def testVarArgs[A: Type](exprs: VarArgs[A]): Expr[Data] = {
    implicit val dataType: Type[Data] = DataType
    val iterable = exprs.toIterable.map { expr =>
      Expr.quote {
        Data("value: " + Expr.splice(expr).toString)
      }
    }.toSeq

    Expr.quote {
      Data.map(
        "VarArgs.apply" -> Data.list(Expr.splice(VarArgs(iterable*))*),
        "VarArgs.from" -> Data.list(Expr.splice(VarArgs.from(iterable))*)
      )
    }
  }

  def testVarArgsElements[A: Type](exprs: VarArgs[A]): Expr[Data] =
    Expr(exprs.toIterableOption.fold(Data("<splat>")) { elements =>
      Data.list(elements.toList.map(expr => Data(expr.plainPrint))*)
    })

  // Mimics an enum->enum derivation: with lowercase parameterless cases a match built from `Bind(name, Ref(sym))`
  // treats the lowercase name as a variable pattern, so every case collapses to the first one.
  def testEnumDispatch[From: Type, To: Type](from: Expr[From]): Expr[To] = {
    val toChildren = Type[To].exhaustiveChildren.get.toNonEmptyList.toList.toMap
    from.matchOn(Type[From].exhaustiveChildren.get.toNonEmptyList.map { case (name, fromChild) =>
      import fromChild.Underlying as FromChild
      val toChild = toChildren(name)
      import toChild.Underlying as ToChild
      MatchCase.typeMatch[FromChild](FreshName.FromType).map { _ =>
        Expr.singletonOf[ToChild].get.upcast[To]
      }
    })
  }

  def testMatchCaseTypeMatch[A: Type](expr: Expr[A]): Expr[Data] = {
    implicit val dataType: Type[Data] = DataType

    Type[A].exhaustiveChildren
      .fold(Expr(Data("<no exhaustive children>"))) { children =>
        expr.matchOn(children.toNonEmptyList.map { case (name, child) =>
          import child.Underlying as Child
          MatchCase.typeMatch[Child](FreshName.FromType).map { matchedExpr =>
            Expr(
              Data.map(
                "name" -> Data(name),
                "type" -> Data(Type[Child].plainPrint),
                "matchCase" -> Data(matchedExpr.plainPrint)
              )
            )
          }
        })
      }
  }

  /** Each case body is a nested [[Expr.quote]] splicing both the matched expression and the inline-macro argument
    * (which on Scala 3 arrives as an `Inlined` tree); `matchOn` must not let the splice ownership of such nested quotes
    * leak across the match-case boundary.
    */
  def testMatchOnWithNestedQuote[A: Type](expr: Expr[A], suffix: Expr[String]): Expr[String] = {
    implicit val StringType: Type[String] = stringTypeEF

    Type[A].exhaustiveChildren
      .fold(Expr("<no exhaustive children>")) { children =>
        expr.matchOn(children.toNonEmptyList.map { case (name, child) =>
          import child.Underlying as Child
          MatchCase.typeMatch[Child](FreshName.FromType).map { matchedExpr =>
            Expr.quote {
              Expr.splice(Expr(name)) + ": " + Expr.splice(matchedExpr).toString + Expr.splice(suffix)
            }
          }
        })
      }
  }

  def testMatchCasePartition[A: Type, B: Type](expr: Expr[A]): Expr[B] = {
    val matched = MatchCase.typeMatch[B]("matched")
    val either = MatchCase.typeMatch[A]("unmatched").partition { a =>
      if (Type[A] <:< Type.of[AnyRef] && Type[B] <:< Type.of[AnyRef]) Right {
        Expr.quote(Expr.splice(a).asInstanceOf[B])
      }
      else Left(runtimeFail[B])
    }
    either.fold[Expr[B]](throwing => expr.matchOn(matched, throwing), unmatched => expr.matchOn(matched, unmatched))
  }

  def testMatchCaseTraverse[A: Type, B: Type](expr: Expr[A]): Expr[B] = {
    val matched = MatchCase.typeMatch[B]("matched")
    val option = MatchCase.typeMatch[A]("unmatched").traverse { a =>
      if (Type[A] <:< Type.of[AnyRef] && Type[B] <:< Type.of[AnyRef]) Some {
        Expr.quote(Expr.splice(a).asInstanceOf[B])
      }
      else None
    }
    option.fold[Expr[B]](runtimeFail[B]) { unmatched =>
      expr.matchOn(matched, unmatched)
    }
  }

  def testMatchCaseEqValue[A: Type](expr: Expr[A]): Expr[Data] = {
    implicit val dataType: Type[Data] = DataType

    val matched = MatchCase.eqValue[A](expr, "matched")
    val fallback = MatchCase.typeMatch[A]("fallback")
    val result = expr.matchOn(
      matched.map { matchedExpr =>
        Expr(
          Data.map(
            "matched" -> Data(matchedExpr.plainPrint)
          )
        )
      },
      fallback.map { _ =>
        Expr(Data.map("matched" -> Data("<fallback>")))
      }
    )
    result
  }

  def testMatchCaseEqValueSingleton[A: Type]: Expr[Data] = {
    implicit val dataType: Type[Data] = DataType

    val singletonOpt = Expr.singletonOf[A]

    singletonOpt match {
      case Some(singleton) =>
        val matched = MatchCase.eqValue[A](singleton, "matched")
        val fallback = MatchCase.typeMatch[A]("fallback")
        singleton.matchOn(
          matched.map { matchedExpr =>
            Expr(Data.map("singletonOf" -> Data("found"), "matched" -> Data(matchedExpr.plainPrint)))
          },
          fallback.map { _ =>
            Expr(Data.map("singletonOf" -> Data("found"), "matched" -> Data("<fallback>")))
          }
        )
      case None =>
        Expr(Data.map("singletonOf" -> Data("none")))
    }
  }

  def testChildrenSingletonOf[A: Type]: Expr[Data] =
    Type[A].directChildren match {
      case Some(children) =>
        val entries = children.map { case (name, child) =>
          import child.Underlying as Child
          val singletonOpt = Expr.singletonOf[child.Underlying]
          name -> Data(if (singletonOpt.isDefined) "found" else "none")
        }
        Expr(Data(entries.toMap))
      case None =>
        Expr(Data("<no children>"))
    }

  def testSingletonOfTypes[A: Type]: Expr[Data] = {
    def typeOfSingleton[B](singleton: Option[Expr[B]]): Data = singleton.fold(Data("none")) { expr =>
      Data.map("type" -> Data(expr.tpe.plainPrint), "isSingletonType" -> Data(expr.tpe =:= Type[A]))
    }
    Expr(
      Data.map(
        "Expr.singletonOf" -> typeOfSingleton(Expr.singletonOf[A]),
        "SingletonValue.parse" -> typeOfSingleton(SingletonValue.parse[A].toOption.map(_.singletonExpr))
      )
    )
  }

  def testChildrenSingletonOfTypes[A: Type]: Expr[Data] =
    Type[A].directChildren match {
      case Some(children) =>
        val entries = children.map { case (name, child) =>
          import child.Underlying as Child
          name -> Expr.singletonOf[Child].fold(Data("none")) { singleton =>
            Data.map(
              "type" -> Data(singleton.tpe.plainPrint),
              "childType" -> Data(Type[Child].plainPrint),
              "=:=" -> Data(singleton.tpe =:= Type[Child]),
              "<:<" -> Data(singleton.tpe <:< Type[Child]),
              ">:>" -> Data(Type[Child] <:< singleton.tpe)
            )
          }
        }
        Expr(Data(entries.toMap))
      case None =>
        Expr(Data("<no children>"))
    }

  def testSingletonOfExpr[A: Type]: Expr[A] =
    Expr.singletonOf[A].getOrElse(Environment.reportErrorAndAbort(s"No singleton of ${Type[A].prettyPrint}"))

  def testMatchCaseEqValuePartition[A: Type, B: Type](expr: Expr[A]): Expr[B] = {
    val matched = MatchCase.typeMatch[B]("matched")
    val either = MatchCase.eqValue[A](expr).partition { a =>
      if (Type[A] <:< Type.of[AnyRef] && Type[B] <:< Type.of[AnyRef]) Right {
        Expr.quote(Expr.splice(a).asInstanceOf[B])
      }
      else Left(runtimeFail[B])
    }
    either.fold[Expr[B]](throwing => expr.matchOn(matched, throwing), unmatched => expr.matchOn(matched, unmatched))
  }

  def testMatchCaseEqValueDirectStyle[A: Type, B: Type](expr: Expr[A]): Expr[B] = {
    import MatchCase.unsafe.*
    val matched = MatchCase.typeMatch[B]("matched")
    val unmatched: MatchCase[Expr[B]] = fp.DirectStyle[MatchCase].scoped { runSafe =>
      val a: Expr[A] = runSafe(MatchCase.eqValue[A](expr, "unmatched"))
      if (Type[A] <:< Type.of[AnyRef] && Type[B] <:< Type.of[AnyRef]) {
        Expr.quote(Expr.splice(a).asInstanceOf[B])
      } else runtimeFail[B]
    }
    expr.matchOn(matched, unmatched)
  }

  def testValDefsOfType[A: Type, B: Type](value: Expr[A], widened: Expr[B]): Expr[Data] = {
    val viaVal = ValDefs.createVal[A](value, "a").use(identity)
    val viaVar = ValDefs.createVar[A](Expr.quote(null.asInstanceOf[A]), "b").use { case (b, set) =>
      Expr.quote {
        var iterations = 0
        while (iterations < 1) {
          Expr.splice(set(Expr.quote {
            val actual = Expr.splice(widened)
            actual.asInstanceOf[A]
          }))
          iterations += 1
        }
        Expr.splice(b)
      }
    }
    val viaLazy = ValDefs.createLazy[A](value, "c").use(identity)
    val viaDef = ValDefs.createDef[A](value, "d").use(identity)
    Expr.quote {
      Data.map(
        "val" -> Data(scala.Predef.identity[A](Expr.splice(viaVal)).toString),
        "var" -> Data(scala.Predef.identity[A](Expr.splice(viaVar)).toString),
        "lazy" -> Data(scala.Predef.identity[A](Expr.splice(viaLazy)).toString),
        "def" -> Data(scala.Predef.identity[A](Expr.splice(viaDef)).toString)
      )
    }
  }

  def testLambdasReturningType[A: Type](value: Expr[A]): Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    val quoted: Expr[Int => A] = Expr.quote { (i: Int) =>
      val _ = i
      Expr.splice(value)
    }
    val built: Expr[Int => A] = LambdaBuilder.of1[Int]("i").map(_ => value).build[A]
    Expr.quote {
      val fromQuoted: A = Expr.splice(quoted).apply(0)
      val fromBuilt: A = Expr.splice(built).apply(0)
      Data.map("quoted" -> Data(fromQuoted.toString), "built" -> Data(fromBuilt.toString))
    }
  }

  def testVarOfLiteralTypeFromCodec: Expr[Data] = {
    val two: Type[Int] = Type.IntCodec.toType(2)
    val result = {
      implicit val intType: Type[Int] = two
      ValDefs.createVar[Int](Expr(2), "two").use { case (v, set) =>
        Expr.quote {
          Expr.splice(set(Expr(2)))
          Expr.splice(v)
        }
      }
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  // Scala 3.10 fails with "Recursion limit exceeded" on an expression nested deeper than its `-Xmax-fuel` allows (under
  // 300 levels of `a + b` by default, https://github.com/scala/scala3/pull/25937), so the sum of hundreds of lazy vals
  // is built as a balanced tree, not as a left-nested chain.
  private def sumOfLazyVals(lazyVals: IndexedSeq[Expr[Int]]): Expr[Int] = {
    implicit val intType: Type[Int] = IntType
    if (lazyVals.isEmpty) Expr(0)
    else if (lazyVals.size == 1) lazyVals.head
    else {
      val (left, right) = lazyVals.splitAt(lazyVals.size / 2)
      val leftSum = sumOfLazyVals(left)
      val rightSum = sumOfLazyVals(right)
      Expr.quote(Expr.splice(leftSum) + Expr.splice(rightSum))
    }
  }

  /** Every cached lazy val reads `member` (an expression which might refer to the enclosing class, like `this.field`),
    * so moving the definitions to a holder object must not change what `member` means.
    */
  def testLazyValHoldersReading40(member: Expr[Int]): Expr[Data] = testLazyValHoldersReading(40, member)
  def testLazyValHoldersAroundStrictVals40: Expr[Data] = testLazyValHoldersAroundStrictVals(40)
  def testLazyValHoldersAroundStrictVals300: Expr[Data] = testLazyValHoldersAroundStrictVals(300)
  def testLazyValHolders10: Expr[Data] = testLazyValHolders(10)
  def testLazyValHolders40: Expr[Data] = testLazyValHolders(40)
  def testLazyValHolders300: Expr[Data] = testLazyValHolders(300)
  def testLazyValHoldersInLambda40: Expr[() => Int] = testLazyValHoldersInLambda(40)

  def testLazyValHoldersReading(count: Int, member: Expr[Int]): Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    var cache = ValDefsCache.empty
    (0 until count).foreach { i =>
      cache = ValDefBuilder
        .ofLazy[Int](s"lazy$i")
        .buildCachedWith(cache, s"lazy$i")(_ => Expr.quote(Expr.splice(member) + Expr.splice(Expr(i))))
    }
    val lazyVals = (0 until count).flatMap(i => cache.get0Ary[Int](s"lazy$i"))
    cache = ValDefBuilder.ofDef1[Int, Int]("sumAll", "k").buildCachedWith(cache, "sumAll") { case (_, k) =>
      Expr.quote(Expr.splice(k) + Expr.splice(sumOfLazyVals(lazyVals)))
    }
    val sumAll = cache.get1Ary[Int, Int]("sumAll").get
    val result = cache.toValDefs.use(_ => sumAll(Expr(0)))
    Expr.quote(Data(Expr.splice(result)))
  }

  /** A lambda reading `count` cached lazy vals: it captures their holder objects, and must stay serializable. */
  def testLazyValHoldersInLambda(count: Int): Expr[() => Int] = {
    implicit val intType: Type[Int] = IntType
    implicit val fnType: Type[() => Int] = Type.of[() => Int]
    var cache = ValDefsCache.empty
    (0 until count).foreach { i =>
      cache = ValDefBuilder.ofLazy[Int](s"lazy$i").buildCachedWith(cache, s"lazy$i")(_ => Expr(i))
    }
    val lazyVals = (0 until count).flatMap(i => cache.get0Ary[Int](s"lazy$i"))
    val sum = sumOfLazyVals(lazyVals)
    cache.toValDefs.use(_ => Expr.quote(() => Expr.splice(sum)))
  }

  /** `count` cached `lazy val`s - every 7th reads the previous one - read by one cached `def`. Over `count` of 254, the
    * `def` could not have been compiled, if the `lazy val`s were passed to it as parameters.
    */
  def testLazyValHolders(count: Int): Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    var cache = ValDefsCache.empty
    (0 until count).foreach { i =>
      val previous = if (i % 7 == 0 && i > 0) cache.get0Ary[Int](s"lazy${i - 1}") else None
      cache = ValDefBuilder
        .ofLazy[Int](s"lazy$i")
        .buildCachedWith(cache, s"lazy$i")(_ => previous.fold(Expr(i * 2))(p => Expr.quote(Expr.splice(p) + 1)))
    }
    val lazyVals = (0 until count).flatMap(i => cache.get0Ary[Int](s"lazy$i"))
    cache = ValDefBuilder.ofDef1[Int, Int]("sumAll", "k").buildCachedWith(cache, "sumAll") { case (_, k) =>
      Expr.quote(Expr.splice(k) + Expr.splice(sumOfLazyVals(lazyVals)))
    }
    val sumAll = cache.get1Ary[Int, Int]("sumAll").get
    val result = cache.toValDefs.use(_ => sumAll(Expr(1000)))
    Expr.quote(Data(Expr.splice(result)))
  }

  /** Like [[testLazyValHolders]], but with a strict `val` after every 20 `lazy val`s, which reads the previous one, and
    * the 16th `lazy val` after it reads that `val` - the holders must not be moved over them.
    */
  def testLazyValHoldersAroundStrictVals(count: Int): Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    var cache = ValDefsCache.empty
    var latestStrict = Option.empty[Expr[Int]]
    (0 until count).foreach { i =>
      if (i % 20 == 10) {
        val previous = cache.get0Ary[Int](s"lazy${i - 1}").get
        cache = ValDefBuilder
          .ofVal[Int](s"strict$i")
          .buildCachedWith(cache, s"strict$i")(_ => Expr.quote(Expr.splice(previous) + 100))
        latestStrict = cache.get0Ary[Int](s"strict$i")
      }
      val previous = if (i % 7 == 0 && i > 0) cache.get0Ary[Int](s"lazy${i - 1}") else None
      cache = ValDefBuilder.ofLazy[Int](s"lazy$i").buildCachedWith(cache, s"lazy$i") { _ =>
        if (i % 20 == 15 && latestStrict.isDefined) {
          val strict = latestStrict.get
          Expr.quote(Expr.splice(strict) + 1)
        } else previous.fold(Expr(i * 2))(p => Expr.quote(Expr.splice(p) + 1))
      }
    }
    val lazyVals = (0 until count).flatMap(i => cache.get0Ary[Int](s"lazy$i"))
    cache = ValDefBuilder.ofDef1[Int, Int]("sumAll", "k").buildCachedWith(cache, "sumAll") { case (_, k) =>
      Expr.quote(Expr.splice(k) + Expr.splice(sumOfLazyVals(lazyVals)))
    }
    val sumAll = cache.get1Ary[Int, Int]("sumAll").get
    val result = cache.toValDefs.use(_ => sumAll(Expr(1000)))
    Expr.quote(Data(Expr.splice(result)))
  }

  def testValDefsCreateAndUse: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    val valValue = ValDefs.createVal(Expr(1), "a").use { (a: Expr[Int]) =>
      Expr.quote(Expr.splice(a) + 1)
    }
    val varValue = ValDefs.createVar(Expr(1), "b").use { case (b, set) =>
      Expr.quote {
        Expr.splice(set(Expr.quote(Expr.splice(b) + 1)))
        Expr.splice(b) * 10
      }
    }
    val lazyValue = ValDefs.createLazy(Expr(1), "c").use { (c: Expr[Int]) =>
      Expr.quote((Expr.splice(c) + 2) * 100)
    }
    val defValue = ValDefs.createDef(Expr(1), "d").use { (a: Expr[Int]) =>
      Expr.quote((Expr.splice(a) + 3) * 1000)
    }

    Expr.quote {
      Data.map(
        "val" -> Data(Expr.splice(valValue)),
        "var" -> Data(Expr.splice(varValue)),
        "lazy" -> Data(Expr.splice(lazyValue)),
        "def" -> Data(Expr.splice(defValue))
      )
    }
  }

  // On Scala 3 a `ValDefs.createVal(...).use { ... }` Block landing inside a quoted lambda body must have its fresh val
  // owned by the lambda, not by the macro entry, or `-Xcheck-macros` aborts with "Block contains definition with
  // different owners". This simple shape passes; the same failure is known to need a fuller MIO.scoped/ValDefsCache/
  // recursive derivation structure to trip, which has no minimal reproduction yet.
  def testNestedValDefsInsideLambdaBuilder: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    def attempt(remaining: List[Int], previous: Expr[Int]): Expr[Int] = remaining match {
      case n :: rest =>
        ValDefs.createVal[Int](Expr.quote(Expr.splice(previous) + Expr.splice(Expr(n))), "attempt").use { result =>
          Expr.quote(if (Expr.splice(result) > 100) Expr.splice(result) else Expr.splice(attempt(rest, result)))
        }
      case Nil => previous
    }
    val fn = LambdaBuilder.of1[Int]("start").map(start => attempt(List(1, 2, 3), start)).build[Int]
    Expr.quote(Data(Expr.splice(fn).apply(10)))
  }

  private def attemptChain(remaining: List[Int])(implicit IntT: Type[Int]): Expr[Int] = remaining match {
    case n :: rest =>
      ValDefs.createVal[Int](Expr(n), "attempt").use { r =>
        Expr.quote(if (Expr.splice(r) > 100) Expr.splice(r) else Expr.splice(attemptChain(rest)))
      }
    case Nil => Expr(0)
  }

  def testMatchCaseChainInsideSpliceOfQuotedLambda: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    implicit val eitherType: Type[Either[String, Int]] = Type.of[Either[String, Int]]
    implicit val rightType: Type[Right[String, Int]] = Type.of[Right[String, Int]]
    implicit val leftType: Type[Left[String, Int]] = Type.of[Left[String, Int]]
    def foldAll(remaining: List[Expr[Either[String, Int]]], sum: Expr[Int]): Expr[Either[String, Int]] =
      remaining match {
        case r :: rest =>
          ValDefs.createVal[Either[String, Int]](r, "either").use { bound =>
            MatchCase.matchOn[Either[String, Int], Either[String, Int]](bound)(
              fp.data.NonEmptyVector(
                MatchCase.typeMatch[Right[String, Int]]("right").map { right =>
                  foldAll(rest, Expr.quote(Expr.splice(sum) + Expr.splice(right).value))
                },
                MatchCase.typeMatch[Left[String, Int]]("left").map { left =>
                  Expr.quote(Expr.splice(left): Either[String, Int])
                }
              )
            )
          }
        case Nil => Expr.quote(Right(Expr.splice(sum)): Either[String, Int])
      }
    val fn: Expr[Int => Either[String, Int]] = Expr.quote { (i: Int) =>
      Expr.splice(
        foldAll(List(Expr.quote(Right(i): Either[String, Int]), Expr.quote(Right(i + 1): Either[String, Int])), Expr(0))
      )
    }
    Expr.quote(Data(Expr.splice(fn).apply(10).toString))
  }

  def testValDefsInsideSpliceOfQuotedLambda: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    val fn: Expr[Int => Int] = Expr.quote((i: Int) => i + Expr.splice(attemptChain(List(1, 2, 3))))
    Expr.quote(Data(Expr.splice(fn).apply(10)))
  }

  def testQuotedLambdaWithValDefsInsideLambdaBuilder: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    val fn = LambdaBuilder
      .of1[Int]("start")
      .map(start => Expr.quote(Expr.splice(start) + ((j: Int) => j + Expr.splice(attemptChain(List(1, 2, 3))))(1)))
      .build[Int]
    Expr.quote(Data(Expr.splice(fn).apply(10)))
  }

  def testLambdaBuilderWithValDefsInsideSpliceOfQuotedLambda: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    val fn: Expr[Int => Int] = Expr.quote { (i: Int) =>
      Expr
        .splice {
          LambdaBuilder
            .of1[Int]("start")
            .map(start => Expr.quote(Expr.splice(start) + Expr.splice(attemptChain(List(1, 2, 3)))))
            .build[Int]
        }
        .apply(i)
    }
    Expr.quote(Data(Expr.splice(fn).apply(10)))
  }

  def testValDefsNextToQuotedValsInsideSpliceOfQuotedLambda: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    implicit val listIntType: Type[List[Int]] = Type.of[List[Int]]
    def bindAll(remaining: List[Expr[Int]], bound: List[Expr[Int]]): Expr[List[Int]] = remaining match {
      case r :: rest => ValDefs.createVal[Int](r, "bound").use(ref => bindAll(rest, ref :: bound))
      case Nil       =>
        bound.reverse.foldRight(Expr.quote(List.empty[Int])) { (r, acc) =>
          Expr.quote(Expr.splice(r) :: Expr.splice(acc))
        }
    }
    val fn: Expr[Int => List[Int]] =
      Expr.quote((i: Int) => Expr.splice(bindAll(List(Expr.quote(i), Expr.quote(i + 1)), Nil)))
    Expr.quote(Data(Expr.splice(fn).apply(10).mkString(",")))
  }

  def testValDefsNextToQuotedValsInsideLambdaBuilder: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    implicit val listIntType: Type[List[Int]] = Type.of[List[Int]]
    def bindAll(remaining: List[Expr[Int]], bound: List[Expr[Int]]): Expr[List[Int]] = remaining match {
      case r :: rest => ValDefs.createVal[Int](r, "bound").use(ref => bindAll(rest, ref :: bound))
      case Nil       =>
        bound.reverse.foldRight(Expr.quote(List.empty[Int])) { (r, acc) =>
          Expr.quote(Expr.splice(r) :: Expr.splice(acc))
        }
    }
    val fn = LambdaBuilder
      .of1[Int]("start")
      .map(start => bindAll(List(start, Expr.quote(Expr.splice(start) + 1)), Nil))
      .build[List[Int]]
    Expr.quote(Data(Expr.splice(fn).apply(10).mkString(",")))
  }

  def testLambdaInsideValInsideQuotedLambda: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    implicit val stringType: Type[String] = StringType
    val fn: Expr[Int => String] = Expr.quote { (x: Int) =>
      val described: String = Expr.splice {
        val describe = LambdaBuilder
          .of1[Int]("value")
          .map(value => Expr.quote("value " + Expr.splice(value).toString))
          .build[String]
        ValDefs.createVal(Expr.quote(x), "item").use { (item: Expr[Int]) =>
          Expr.quote(Option(Expr.splice(item)).map(Expr.splice(describe)).getOrElse(""))
        }
      }
      described.toUpperCase
    }
    Expr.quote {
      Data.map("result" -> Data(Expr.splice(fn).apply(21)))
    }
  }

  def testValDefsInsideQuotedLambda: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    val fn: Expr[Int => Int] = Expr.quote { (x: Int) =>
      Expr.splice {
        ValDefs.createVal(Expr.quote(x), "inner").use { (inner: Expr[Int]) =>
          Expr.quote(Expr.splice(inner) * 2)
        }
      }
    }
    Expr.quote {
      Data.map("result" -> Data(Expr.splice(fn).apply(21)))
    }
  }

  def testValDefsVarInWhileLoop: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    implicit val stringType: Type[String] = StringType

    val simpleLoop: Expr[Int] = ValDefs.createVar[Int](Expr(0), "_n").use { case (n, setN) =>
      Expr.quote {
        var i = 0
        while (i < 5) {
          Expr.splice(setN(Expr.quote(Expr.splice(n) + 1)))
          i += 1
        }
        Expr.splice(n)
      }
    }

    val dispatchResult: Expr[Int] = {
      val countVar = ValDefs.createVar[Int](Expr(0), "_count")
      val keyVar = ValDefs.createVar[String](Expr(""), "_key")

      ValDefsTraverse
        .map2(countVar, keyVar) { case ((countGet, countSet), (keyGet, keySet)) =>
          (countGet, countSet, keyGet, keySet)
        }
        .use { case (countGet, countSet, keyGet, keySet) =>
          val dispatch: Expr[Unit] = Expr.quote {
            if (Expr.splice(keyGet) == "increment")
              Expr.splice(countSet(Expr.quote(Expr.splice(countGet) + 1)))
            else ()
          }

          Expr.quote {
            Expr.splice(keySet(Expr("increment")))
            Expr.splice(dispatch)
            Expr.splice(keySet(Expr("skip")))
            Expr.splice(dispatch)
            Expr.splice(keySet(Expr("increment")))
            Expr.splice(dispatch)
            Expr.splice(keySet(Expr("increment")))
            Expr.splice(dispatch)
            Expr.splice(countGet)
          }
        }
    }

    Expr.quote {
      Data.map(
        "simpleLoop" -> Data(Expr.splice(simpleLoop)),
        "dispatchResult" -> Data(Expr.splice(dispatchResult))
      )
    }
  }

  def testValDefsPartitionAndClose[A: Type, B: Type](expr: Expr[A]): Expr[B] = {
    val either = ValDefs.createDef(expr, "a").partition { a =>
      if (Type[A] <:< Type.of[AnyRef] && Type[B] <:< Type.of[AnyRef]) Right {
        Expr.quote(Expr.splice(a).asInstanceOf[B])
      }
      else Left(runtimeFail[B])
    }
    either.fold[Expr[B]](_.close, _.close)
  }

  def testValDefsTraverseAndClose[A: Type, B: Type](expr: Expr[A]): Expr[B] = {
    val option = ValDefs.createDef(expr, "a").traverse { a =>
      if (Type[A] <:< Type.of[AnyRef] && Type[B] <:< Type.of[AnyRef]) Some {
        Expr.quote(Expr.splice(a).asInstanceOf[B])
      }
      else None
    }
    option.fold[Expr[B]](runtimeFail)(_.close)
  }

  def testValDefsMap2DoesNotDoubleCreate: Expr[Data] = {
    implicit val intType: Type[Int] = IntType

    // ValDefs.map2's second argument is by-name. When `traverse`/`sequence` route a freshly created val through it,
    // forcing it twice would emit the definitions from the first evaluation but reference the Ref from the second
    // (discarded) one - a dangling reference in the generated code.
    val summed: Expr[Int] = List(Expr(10), Expr(20), Expr(30))
      .traverse(e => ValDefs.createVal(e, "x"))
      .use { (refs: List[Expr[Int]]) =>
        refs.foldLeft(Expr(0))((acc, ref) => Expr.quote(Expr.splice(acc) + Expr.splice(ref)))
      }

    Expr.quote {
      Data.map(
        "summed" -> Data(Expr.splice(summed))
      )
    }
  }

  def testValDefBuilderCreateAndUse: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    // val has setter, cannot call itself, etc, so we're ignoring the Unit parameter
    val valValue = ValDefBuilder.ofVal[Int]("valExample").map(_ => Expr.quote(1)).build.close
    // var has setter, we could pass it to somewhere, but we're ignoring it here
    val varValue = ValDefBuilder.ofVar[Int]("varExample").map(_ => Expr.quote(2)).build.close
    // lazy val can refer to itself, we could pass it somewhere, but we're ignoring it here
    val lazyValue = ValDefBuilder.ofLazy[Int]("lazyExample").map(_ => Expr.quote(3)).build.close

    // def can refer to itself, we could pass it somewhere, but we're ignoring it here
    // format: off
    val def0Value = ValDefBuilder.ofDef0[Int]("def0Example").buildWith(_ => Expr.quote(0)).close
    val def1Value = ValDefBuilder
      .ofDef1[Int, Int]("def1Example", "a")
      .buildWith { case (_, a) =>
        Expr.quote(Expr.splice(a) * 10)
      }
      .use(_(Expr.quote(1)))
    val def2Value = ValDefBuilder
      .ofDef2[Int, Int, Int]("def2Example", "a", "b")
      .buildWith { case (_, (a, b)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2)))
    val def3Value = ValDefBuilder
      .ofDef3[Int, Int, Int, Int]("def3Example", "a", "b", "c")
      .buildWith { case (_, (a, b, c)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3)))
    val def4Value = ValDefBuilder
      .ofDef4[Int, Int, Int, Int, Int]("def4Example", "a", "b", "c", "d")
      .buildWith { case (_, (a, b, c, d)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4)))
    val def5Value = ValDefBuilder
      .ofDef5[Int, Int, Int, Int, Int, Int]("def5Example", "a", "b", "c", "d", "e")
      .buildWith { case (_, (a, b, c, d, e)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5)))
    val def6Value = ValDefBuilder
      .ofDef6[Int, Int, Int, Int, Int, Int, Int]("def6Example", "a", "b", "c", "d", "e", "f")
      .buildWith { case (_, (a, b, c, d, e, f)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6)))
    val def7Value = ValDefBuilder
      .ofDef7[Int, Int, Int, Int, Int, Int, Int, Int]("def7Example", "a", "b", "c", "d", "e", "f", "g")
      .buildWith { case (_, (a, b, c, d, e, f, g)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7)))
    val def8Value = ValDefBuilder
      .ofDef8[Int, Int, Int, Int, Int, Int, Int, Int, Int]("def8Example", "a", "b", "c", "d", "e", "f", "g", "h")
      .buildWith { case (_, (a, b, c, d, e, f, g, h)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8)))
    val def9Value = ValDefBuilder
      .ofDef9[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def9Example", "a", "b", "c", "d", "e", "f", "g", "h", "i")
      .buildWith { case (_, (a, b, c, d, e, f, g, h, i)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9)))
    val def10Value = ValDefBuilder
      .ofDef10[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def10Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j")
      .buildWith { case (_, (a, b, c, d, e, f, g, h, i, j)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10)))
    val def11Value = ValDefBuilder
      .ofDef11[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def11Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k")
      .buildWith { case (_, (a, b, c, d, e, f, g, h, i, j, k)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11)))
    val def12Value = ValDefBuilder
      .ofDef12[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def12Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l")
      .buildWith { case (_, (a, b, c, d, e, f, g, h, i, j, k, l)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12)))
    val def13Value = ValDefBuilder
      .ofDef13[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def13Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m")
      .buildWith { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13)))
    val def14Value = ValDefBuilder
      .ofDef14[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def14Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n")
      .buildWith { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14)))
    val def15Value = ValDefBuilder
      .ofDef15[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def15Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o")
      .buildWith { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14), Expr.quote(15)))
    val def16Value = ValDefBuilder
      .ofDef16[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def16Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p")
      .buildWith { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14), Expr.quote(15), Expr.quote(16)))
    val def17Value = ValDefBuilder
      .ofDef17[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def17Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q")
      .buildWith { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14), Expr.quote(15), Expr.quote(16), Expr.quote(17)))
    val def18Value = ValDefBuilder
      .ofDef18[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def18Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r")
      .buildWith { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q) + Expr.splice(r)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14), Expr.quote(15), Expr.quote(16), Expr.quote(17), Expr.quote(18)))
    val def19Value = ValDefBuilder
      .ofDef19[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def19Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s")
      .buildWith { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q) + Expr.splice(r) + Expr.splice(s)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14), Expr.quote(15), Expr.quote(16), Expr.quote(17), Expr.quote(18), Expr.quote(19)))
    val def20Value = ValDefBuilder
      .ofDef20[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def20Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t")
      .buildWith { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q) + Expr.splice(r) + Expr.splice(s) + Expr.splice(t)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14), Expr.quote(15), Expr.quote(16), Expr.quote(17), Expr.quote(18), Expr.quote(19), Expr.quote(20)))
    val def21Value = ValDefBuilder
      .ofDef21[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def21Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t", "u")
      .buildWith { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q) + Expr.splice(r) + Expr.splice(s) + Expr.splice(t) + Expr.splice(u)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14), Expr.quote(15), Expr.quote(16), Expr.quote(17), Expr.quote(18), Expr.quote(19), Expr.quote(20), Expr.quote(21)))
    val def22Value = ValDefBuilder
      .ofDef22[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def22Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t", "u", "v")
      .buildWith { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v)) =>
        Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q) + Expr.splice(r) + Expr.splice(s) + Expr.splice(t) + Expr.splice(u) + Expr.splice(v)) * 10)
      }
      .use(_(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14), Expr.quote(15), Expr.quote(16), Expr.quote(17), Expr.quote(18), Expr.quote(19), Expr.quote(20), Expr.quote(21), Expr.quote(22)))
    // format: on

    Expr.quote {
      Data.map(
        "val" -> Data(Expr.splice(valValue)),
        "var" -> Data(Expr.splice(varValue)),
        "lazy" -> Data(Expr.splice(lazyValue)),
        "def0" -> Data(Expr.splice(def0Value)),
        "def1" -> Data(Expr.splice(def1Value)),
        "def2" -> Data(Expr.splice(def2Value)),
        "def3" -> Data(Expr.splice(def3Value)),
        "def4" -> Data(Expr.splice(def4Value)),
        "def5" -> Data(Expr.splice(def5Value)),
        "def6" -> Data(Expr.splice(def6Value)),
        "def7" -> Data(Expr.splice(def7Value)),
        "def8" -> Data(Expr.splice(def8Value)),
        "def9" -> Data(Expr.splice(def9Value)),
        "def10" -> Data(Expr.splice(def10Value)),
        "def11" -> Data(Expr.splice(def11Value)),
        "def12" -> Data(Expr.splice(def12Value)),
        "def13" -> Data(Expr.splice(def13Value)),
        "def14" -> Data(Expr.splice(def14Value)),
        "def15" -> Data(Expr.splice(def15Value)),
        "def16" -> Data(Expr.splice(def16Value)),
        "def17" -> Data(Expr.splice(def17Value)),
        "def18" -> Data(Expr.splice(def18Value)),
        "def19" -> Data(Expr.splice(def19Value)),
        "def20" -> Data(Expr.splice(def20Value)),
        "def21" -> Data(Expr.splice(def21Value)),
        "def22" -> Data(Expr.splice(def22Value))
      )
    }
  }

  def testValDefBuilderPartitionAndClose[A: Type, B: Type](expr: Expr[A]): Expr[B] = {
    val either = ValDefBuilder.ofDef0[B]("a").map(_ => expr).partition { a =>
      if (Type[A] <:< Type.of[AnyRef] && Type[B] <:< Type.of[AnyRef]) Right {
        Expr.quote(Expr.splice(a).asInstanceOf[B])
      }
      else Left(runtimeFail[B])
    }
    either.fold[ValDefs[Expr[B]]](_.build, _.build).close
  }

  def testValDefBuilderTraverseAndClose[A: Type, B: Type](expr: Expr[A]): Expr[B] = {
    val option = ValDefBuilder.ofDef0[B]("a").map(_ => expr).traverse { a =>
      if (Type[A] <:< Type.of[AnyRef] && Type[B] <:< Type.of[AnyRef]) Some {
        Expr.quote(Expr.splice(a).asInstanceOf[B])
      }
      else None
    }
    option.fold[Expr[B]](runtimeFail)(_.build.close)
  }

  def testValDefBuilderBuildCachedAndUse: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    var cache = ValDefsCache.empty

    val valBuilder = ValDefBuilder.ofVal[Int]("valExample")
    cache = valBuilder.buildCachedWith(cache, "valKey")(_ => Expr.quote(1))
    val valValue = cache.get0Ary[Int]("valKey").fold(Expr.quote(0))(identity)

    val varBuilder = ValDefBuilder.ofVar[Int]("varExample")
    cache = varBuilder.buildCachedWith(cache, "varKey")(_ => Expr.quote(2))
    val varGetter = cache.get0Ary[Int]("varKey").fold(Expr.quote(0))(identity)
    val varValue = varGetter // the setter is checked by testValDefBuilderBuildCachedVarGetterSetter

    val lazyBuilder = ValDefBuilder.ofLazy[Int]("lazyExample")
    cache = lazyBuilder.buildCachedWith(cache, "lazyKey")(_ => Expr.quote(3))
    val lazyValue = cache.get0Ary[Int]("lazyKey").fold(Expr.quote(0))(identity)

    val def0Builder = ValDefBuilder.ofDef0[Int]("def0Example")
    cache = def0Builder.buildCachedWith(cache, "def0Key")(_ => Expr.quote(0))
    val def0Value = cache.get0Ary[Int]("def0Key").fold(Expr.quote(0))(identity)

    // format: off
    val def1Builder = ValDefBuilder.ofDef1[Int, Int]("def1Example", "a")
    cache = def1Builder.buildCachedWith(cache, "def1Key") { case (_, a) => Expr.quote(Expr.splice(a) * 10) }
    val def1Value = cache.get1Ary[Int, Int]("def1Key").fold(Expr.quote(0))(_(Expr.quote(1)))

    val def2Builder = ValDefBuilder.ofDef2[Int, Int, Int]("def2Example", "a", "b")
    cache = def2Builder.buildCachedWith(cache, "def2Key") { case (_, (a, b)) => Expr.quote((Expr.splice(a) + Expr.splice(b)) * 10) }
    val def2Value = cache.get2Ary[Int, Int, Int]("def2Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2)))

    val def3Builder = ValDefBuilder.ofDef3[Int, Int, Int, Int]("def3Example", "a", "b", "c")
    cache = def3Builder.buildCachedWith(cache, "def3Key") { case (_, (a, b, c)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c)) * 10) }
    val def3Value = cache.get3Ary[Int, Int, Int, Int]("def3Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3)))

    val def4Builder = ValDefBuilder.ofDef4[Int, Int, Int, Int, Int]("def4Example", "a", "b", "c", "d")
    cache = def4Builder.buildCachedWith(cache, "def4Key") { case (_, (a, b, c, d)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d)) * 10) }
    val def4Value = cache.get4Ary[Int, Int, Int, Int, Int]("def4Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4)))

    val def5Builder = ValDefBuilder.ofDef5[Int, Int, Int, Int, Int, Int]("def5Example", "a", "b", "c", "d", "e")
    cache = def5Builder.buildCachedWith(cache, "def5Key") { case (_, (a, b, c, d, e)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e)) * 10) }
    val def5Value = cache.get5Ary[Int, Int, Int, Int, Int, Int]("def5Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5)))

    val def6Builder = ValDefBuilder.ofDef6[Int, Int, Int, Int, Int, Int, Int]("def6Example", "a", "b", "c", "d", "e", "f")
    cache = def6Builder.buildCachedWith(cache, "def6Key") { case (_, (a, b, c, d, e, f)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f)) * 10) }
    val def6Value = cache.get6Ary[Int, Int, Int, Int, Int, Int, Int]("def6Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6)))

    val def7Builder = ValDefBuilder.ofDef7[Int, Int, Int, Int, Int, Int, Int, Int]("def7Example", "a", "b", "c", "d", "e", "f", "g")
    cache = def7Builder.buildCachedWith(cache, "def7Key") { case (_, (a, b, c, d, e, f, g)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g)) * 10) }
    val def7Value = cache.get7Ary[Int, Int, Int, Int, Int, Int, Int, Int]("def7Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7)))

    val def8Builder = ValDefBuilder.ofDef8[Int, Int, Int, Int, Int, Int, Int, Int, Int]("def8Example", "a", "b", "c", "d", "e", "f", "g", "h")
    cache = def8Builder.buildCachedWith(cache, "def8Key") { case (_, (a, b, c, d, e, f, g, h)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h)) * 10) }
    val def8Value = cache.get8Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int]("def8Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8)))

    val def9Builder = ValDefBuilder.ofDef9[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def9Example", "a", "b", "c", "d", "e", "f", "g", "h", "i")
    cache = def9Builder.buildCachedWith(cache, "def9Key") { case (_, (a, b, c, d, e, f, g, h, i)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i)) * 10) }
    val def9Value = cache.get9Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def9Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9)))

    val def10Builder = ValDefBuilder.ofDef10[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def10Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j")
    cache = def10Builder.buildCachedWith(cache, "def10Key") { case (_, (a, b, c, d, e, f, g, h, i, j)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j)) * 10) }
    val def10Value = cache.get10Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def10Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10)))

    val def11Builder = ValDefBuilder.ofDef11[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def11Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k")
    cache = def11Builder.buildCachedWith(cache, "def11Key") { case (_, (a, b, c, d, e, f, g, h, i, j, k)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k)) * 10) }
    val def11Value = cache.get11Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def11Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11)))

    val def12Builder = ValDefBuilder.ofDef12[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def12Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l")
    cache = def12Builder.buildCachedWith(cache, "def12Key") { case (_, (a, b, c, d, e, f, g, h, i, j, k, l)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l)) * 10) }
    val def12Value = cache.get12Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def12Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12)))

    val def13Builder = ValDefBuilder.ofDef13[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def13Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m")
    cache = def13Builder.buildCachedWith(cache, "def13Key") { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m)) * 10) }
    val def13Value = cache.get13Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def13Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13)))

    val def14Builder = ValDefBuilder.ofDef14[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def14Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n")
    cache = def14Builder.buildCachedWith(cache, "def14Key") { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n)) * 10) }
    val def14Value = cache.get14Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def14Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14)))

    val def15Builder = ValDefBuilder.ofDef15[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def15Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o")
    cache = def15Builder.buildCachedWith(cache, "def15Key") { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o)) * 10) }
    val def15Value = cache.get15Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def15Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14), Expr.quote(15)))

    val def16Builder = ValDefBuilder.ofDef16[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def16Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p")
    cache = def16Builder.buildCachedWith(cache, "def16Key") { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p)) * 10) }
    val def16Value = cache.get16Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def16Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14), Expr.quote(15), Expr.quote(16)))

    val def17Builder = ValDefBuilder.ofDef17[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def17Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q")
    cache = def17Builder.buildCachedWith(cache, "def17Key") { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q)) * 10) }
    val def17Value = cache.get17Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def17Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14), Expr.quote(15), Expr.quote(16), Expr.quote(17)))

    val def18Builder = ValDefBuilder.ofDef18[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def18Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r")
    cache = def18Builder.buildCachedWith(cache, "def18Key") { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q) + Expr.splice(r)) * 10) }
    val def18Value = cache.get18Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def18Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14), Expr.quote(15), Expr.quote(16), Expr.quote(17), Expr.quote(18)))

    val def19Builder = ValDefBuilder.ofDef19[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def19Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s")
    cache = def19Builder.buildCachedWith(cache, "def19Key") { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q) + Expr.splice(r) + Expr.splice(s)) * 10) }
    val def19Value = cache.get19Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def19Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14), Expr.quote(15), Expr.quote(16), Expr.quote(17), Expr.quote(18), Expr.quote(19)))

    val def20Builder = ValDefBuilder.ofDef20[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def20Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t")
    cache = def20Builder.buildCachedWith(cache, "def20Key") { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q) + Expr.splice(r) + Expr.splice(s) + Expr.splice(t)) * 10) }
    val def20Value = cache.get20Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def20Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14), Expr.quote(15), Expr.quote(16), Expr.quote(17), Expr.quote(18), Expr.quote(19), Expr.quote(20)))

    val def21Builder = ValDefBuilder.ofDef21[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def21Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t", "u")
    cache = def21Builder.buildCachedWith(cache, "def21Key") { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q) + Expr.splice(r) + Expr.splice(s) + Expr.splice(t) + Expr.splice(u)) * 10) }
    val def21Value = cache.get21Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def21Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14), Expr.quote(15), Expr.quote(16), Expr.quote(17), Expr.quote(18), Expr.quote(19), Expr.quote(20), Expr.quote(21)))

    val def22Builder = ValDefBuilder.ofDef22[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def22Example", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t", "u", "v")
    cache = def22Builder.buildCachedWith(cache, "def22Key") { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v)) => Expr.quote((Expr.splice(a) + Expr.splice(b) + Expr.splice(c) + Expr.splice(d) + Expr.splice(e) + Expr.splice(f) + Expr.splice(g) + Expr.splice(h) + Expr.splice(i) + Expr.splice(j) + Expr.splice(k) + Expr.splice(l) + Expr.splice(m) + Expr.splice(n) + Expr.splice(o) + Expr.splice(p) + Expr.splice(q) + Expr.splice(r) + Expr.splice(s) + Expr.splice(t) + Expr.splice(u) + Expr.splice(v)) * 10) }
    val def22Value = cache.get22Ary[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("def22Key").fold(Expr.quote(0))(f => f(Expr.quote(1), Expr.quote(2), Expr.quote(3), Expr.quote(4), Expr.quote(5), Expr.quote(6), Expr.quote(7), Expr.quote(8), Expr.quote(9), Expr.quote(10), Expr.quote(11), Expr.quote(12), Expr.quote(13), Expr.quote(14), Expr.quote(15), Expr.quote(16), Expr.quote(17), Expr.quote(18), Expr.quote(19), Expr.quote(20), Expr.quote(21), Expr.quote(22)))
    // format: on

    cache.toValDefs.use { _ =>
      Expr.quote {
        Data.map(
          "val" -> Data(Expr.splice(valValue)),
          "var" -> Data(Expr.splice(varValue)),
          "lazy" -> Data(Expr.splice(lazyValue)),
          "def0" -> Data(Expr.splice(def0Value)),
          "def1" -> Data(Expr.splice(def1Value)),
          "def2" -> Data(Expr.splice(def2Value)),
          "def3" -> Data(Expr.splice(def3Value)),
          "def4" -> Data(Expr.splice(def4Value)),
          "def5" -> Data(Expr.splice(def5Value)),
          "def6" -> Data(Expr.splice(def6Value)),
          "def7" -> Data(Expr.splice(def7Value)),
          "def8" -> Data(Expr.splice(def8Value)),
          "def9" -> Data(Expr.splice(def9Value)),
          "def10" -> Data(Expr.splice(def10Value)),
          "def11" -> Data(Expr.splice(def11Value)),
          "def12" -> Data(Expr.splice(def12Value)),
          "def13" -> Data(Expr.splice(def13Value)),
          "def14" -> Data(Expr.splice(def14Value)),
          "def15" -> Data(Expr.splice(def15Value)),
          "def16" -> Data(Expr.splice(def16Value)),
          "def17" -> Data(Expr.splice(def17Value)),
          "def18" -> Data(Expr.splice(def18Value)),
          "def19" -> Data(Expr.splice(def19Value)),
          "def20" -> Data(Expr.splice(def20Value)),
          "def21" -> Data(Expr.splice(def21Value)),
          "def22" -> Data(Expr.splice(def22Value))
        )
      }
    }
  }

  def testValDefBuilderBuildCachedVarGetterSetter: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    implicit val unitType: Type[Unit] = UnitType
    var cache = ValDefsCache.empty

    val varBuilder = ValDefBuilder.ofVar[Int]("varExample")
    cache = varBuilder.buildCachedWith(cache, "varKey")(_ => Expr.quote(100))

    val getterOpt = cache.get0Ary[Int]("varKey")
    val getterValue = getterOpt.fold(Expr.quote(0))(identity)

    val setterOpt = cache.get1Ary[Int, Unit]("varKey")

    cache.toValDefs.use { _ =>
      Expr.quote {
        Data.map(
          "getterValue" -> Data(Expr.splice(getterValue)),
          "getterExists" -> Data(Expr.splice(Expr(getterOpt.isDefined))),
          "setterExists" -> Data(Expr.splice(Expr(setterOpt.isDefined)))
        )
      }
    }
  }

  def testLambdaBuilderOfNAndBuild: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    // format: off
    val lambda1 = LambdaBuilder
      .of1[Int]("a")
      .map { case (a) =>
        Expr.quote(Expr.splice(a) + 1)
      }
      .build
    val lambda2 = LambdaBuilder
      .of2[Int, Int]("a", "b")
      .map { case ((a, b)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) + 1)
      }
      .build
    val lambda3 = LambdaBuilder
      .of3[Int, Int, Int]("a", "b", "c")
      .map { case ((a, b, c)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) + 1)
      }
      .build
    val lambda4 = LambdaBuilder
      .of4[Int, Int, Int, Int]("a", "b", "c", "d")
      .map { case ((a, b, c, d)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) + 1)
      }
      .build
    val lambda5 = LambdaBuilder
      .of5[Int, Int, Int, Int, Int]("a", "b", "c", "d", "e")
      .map { case ((a, b, c, d, e)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) + 1)
      }
      .build
    val lambda6 = LambdaBuilder
      .of6[Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f")
      .map { case ((a, b, c, d, e, f)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) + 1)
      }
      .build
    val lambda7 = LambdaBuilder
      .of7[Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g")
      .map { case ((a, b, c, d, e, f, g)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) + 1)
      }
      .build
    val lambda8 = LambdaBuilder
      .of8[Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h")
      .map { case ((a, b, c, d, e, f, g, h)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) + 1)
      }
      .build
    val lambda9 = LambdaBuilder
      .of9[Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i")
      .map { case ((a, b, c, d, e, f, g, h, i)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) + 1)
      }
      .build
    val lambda10 = LambdaBuilder
      .of10[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j")
      .map { case ((a, b, c, d, e, f, g, h, i, j)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) + 1)
      }
      .build
    val lambda11 = LambdaBuilder
      .of11[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k")
      .map { case ((a, b, c, d, e, f, g, h, i, j, k)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) + 1)
      }
      .build
    val lambda12 = LambdaBuilder
      .of12[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l")
      .map { case ((a, b, c, d, e, f, g, h, i, j, k, l)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) + 1)
      }
      .build
    val lambda13 = LambdaBuilder
      .of13[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m")
      .map { case ((a, b, c, d, e, f, g, h, i, j, k, l, m)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) + 1)
      }
      .build
    val lambda14 = LambdaBuilder
      .of14[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n")
      .map { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) + 1)
      }
      .build
    val lambda15 = LambdaBuilder
      .of15[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o")
      .map { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n, o)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) + 1)
      }
      .build
    val lambda16 = LambdaBuilder
      .of16[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p")
      .map { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) + 1)
      }
      .build
    val lambda17 = LambdaBuilder
      .of17[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q")
      .map { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) + 1)
      }
      .build
    val lambda18 = LambdaBuilder
      .of18[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r")
      .map { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) * Expr.splice(r) + 1)
      }
      .build
    val lambda19 = LambdaBuilder
      .of19[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s")
      .map { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) * Expr.splice(r) * Expr.splice(s) + 1)
      }
      .build
    val lambda20 = LambdaBuilder
      .of20[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t")
      .map { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) * Expr.splice(r) * Expr.splice(s) * Expr.splice(t) + 1)
      }
      .build
    val lambda21 = LambdaBuilder
      .of21[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t", "u")
      .map { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) * Expr.splice(r) * Expr.splice(s) * Expr.splice(t) * Expr.splice(u) + 1)
      }
      .build
    val lambda22 = LambdaBuilder
      .of22[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t", "u", "v")
      .map { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v)) =>
        Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) * Expr.splice(r) * Expr.splice(s) * Expr.splice(t) * Expr.splice(u) * Expr.splice(v) + 1)
      }
      .build
    // format: on
    Expr.quote {
      Data.map(
        "of1" -> Data(Expr.splice(lambda1)(2)),
        "of2" -> Data(Expr.splice(lambda2)(2, 3)),
        "of3" -> Data(Expr.splice(lambda3)(2, 3, 5)),
        "of4" -> Data(Expr.splice(lambda4)(2, 3, 5, 7)),
        "of5" -> Data(Expr.splice(lambda5)(2, 3, 5, 7, 11)),
        "of6" -> Data(Expr.splice(lambda6)(2, 3, 5, 7, 11, 13)),
        "of7" -> Data(Expr.splice(lambda7)(2, 3, 5, 7, 11, 13, 17)),
        "of8" -> Data(Expr.splice(lambda8)(2, 3, 5, 7, 11, 13, 17, 19)),
        "of9" -> Data(Expr.splice(lambda9)(2, 3, 5, 7, 11, 13, 17, 19, 23)),
        "of10" -> Data(Expr.splice(lambda10)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29)),
        "of11" -> Data(Expr.splice(lambda11)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31)),
        "of12" -> Data(Expr.splice(lambda12)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37)),
        "of13" -> Data(Expr.splice(lambda13)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41)),
        "of14" -> Data(Expr.splice(lambda14)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43)),
        "of15" -> Data(Expr.splice(lambda15)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47)),
        "of16" -> Data(Expr.splice(lambda16)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53)),
        "of17" -> Data(Expr.splice(lambda17)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59)),
        "of18" -> Data(Expr.splice(lambda18)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61)),
        "of19" -> Data(Expr.splice(lambda19)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61, 67)),
        "of20" -> Data(
          Expr.splice(lambda20)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61, 67, 71)
        ),
        "of21" -> Data(
          Expr.splice(lambda21)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61, 67, 71, 73)
        ),
        "of22" -> Data(
          Expr.splice(lambda22)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61, 67, 71, 73, 79)
        )
      )
    }
  }

  def testLambdaBuilderBuildWith: Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    val lambda = LambdaBuilder
      .of1[Int]("a")
      .buildWith { case (a) => Expr.quote(Expr.splice(a) + 1) }
    Expr.quote {
      Data(Expr.splice(lambda)(2))
    }
  }

  def testLambdaBuilderPartition[A: Type](expr: Expr[A]): Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    val either = LambdaBuilder
      .of1[Int]("a")
      .partition { case (a) =>
        if (Type[A] <:< Type.of[Int]) Right {
          Expr.quote(Expr.splice(expr.upcast[Int]) + Expr.splice(a))
        }
        else Left(runtimeFail[Int])
      }
    val lambda = either.fold[Expr[Int => Int]](_.build, _.build)
    Expr.quote {
      Data(Expr.splice(lambda)(2))
    }
  }

  def testLambdaBuilderTraverse[A: Type](expr: Expr[A]): Expr[Data] = {
    implicit val intType: Type[Int] = IntType
    implicit val intFunctionType: Type[Int => Int] = IntFunctionType
    val option = LambdaBuilder
      .of1[Int]("a")
      .traverse { case (a) =>
        if (Type[A] <:< Type.of[Int]) Some {
          Expr.quote(Expr.splice(expr.upcast[Int]) + Expr.splice(a))
        }
        else None
      }
    val lambda = option.fold[Expr[Int => Int]](runtimeFail)(_.build)
    Expr.quote {
      Data(Expr.splice(lambda)(2))
    }
  }

  // The *ScopeIssue fixtures use a LambdaBuilder/ValDefBuilder inside an Expr.splice, which on Scala 3 runs under a
  // nested Quotes (Q1). If the builder's own '{ ... } used the `quotes` captured at construction (Q0), a Type obtained
  // under Q1 would end up in a quote bound to Q0 - a ScopeException.

  def testLambdaBuilderOf1ScopeIssue: Expr[Data] = {
    val lambda: Expr[Int => Int] = Expr.quote {
      val x: Int => Int = Expr.splice {
        // Not `implicit val t: Type[Int] = ...`: the cross-quotes plugin would rewrite it into code referencing
        // itself, which loops forever - so Type[Int] is passed to a helper instead.
        scopeIssueOf1Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2)))
  }

  private def scopeIssueOf1Inner(implicit intType: Type[Int]): Expr[Int => Int] =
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
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf2ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int) => Int] = Expr.quote {
      val x: (Int, Int) => Int = Expr.splice {
        scopeIssueOf2Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3)))
  }

  private def scopeIssueOf2Inner(implicit intType: Type[Int]): Expr[(Int, Int) => Int] =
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
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf3ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf3Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5)))
  }

  private def scopeIssueOf3Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int) => Int] =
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
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  // format: off
  def testLambdaBuilderOf4ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf4Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7)))
  }

  private def scopeIssueOf4Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of4[Int, Int, Int, Int]("a", "b", "c", "d")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf5ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf5Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11)))
  }

  private def scopeIssueOf5Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of5[Int, Int, Int, Int, Int]("a", "b", "c", "d", "e")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf6ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf6Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11, 13)))
  }

  private def scopeIssueOf6Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of6[Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e, f)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf7ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf7Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11, 13, 17)))
  }

  private def scopeIssueOf7Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of7[Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e, f, g)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf8ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf8Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11, 13, 17, 19)))
  }

  private def scopeIssueOf8Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of8[Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e, f, g, h)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf9ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf9Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11, 13, 17, 19, 23)))
  }

  private def scopeIssueOf9Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of9[Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e, f, g, h, i)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf10ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf10Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29)))
  }

  private def scopeIssueOf10Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of10[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e, f, g, h, i, j)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf11ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf11Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31)))
  }

  private def scopeIssueOf11Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of11[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e, f, g, h, i, j, k)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf12ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf12Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37)))
  }

  private def scopeIssueOf12Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of12[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e, f, g, h, i, j, k, l)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf13ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf13Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41)))
  }

  private def scopeIssueOf13Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of13[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e, f, g, h, i, j, k, l, m)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf14ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf14Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43)))
  }

  private def scopeIssueOf14Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of14[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf15ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf15Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47)))
  }

  private def scopeIssueOf15Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of15[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n, o)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf16ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf16Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53)))
  }

  private def scopeIssueOf16Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of16[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf17ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf17Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59)))
  }

  private def scopeIssueOf17Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of17[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf18ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf18Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61)))
  }

  private def scopeIssueOf18Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of18[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) * Expr.splice(r) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf19ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf19Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61, 67)))
  }

  private def scopeIssueOf19Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of19[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) * Expr.splice(r) * Expr.splice(s) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf20ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf20Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61, 67, 71)))
  }

  private def scopeIssueOf20Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of20[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) * Expr.splice(r) * Expr.splice(s) * Expr.splice(t) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf21ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf21Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61, 67, 71, 73)))
  }

  private def scopeIssueOf21Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of21[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t", "u")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) * Expr.splice(r) * Expr.splice(s) * Expr.splice(t) * Expr.splice(u) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testLambdaBuilderOf22ScopeIssue: Expr[Data] = {
    val lambda: Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] = Expr.quote {
      val x: (Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int = Expr.splice {
        scopeIssueOf22Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(lambda)(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61, 67, 71, 73, 79)))
  }

  private def scopeIssueOf22Inner(implicit intType: Type[Int]): Expr[(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) => Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          LambdaBuilder
            .of22[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t", "u", "v")
            .traverse[MIO, Expr[Int]] { case ((a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) * Expr.splice(r) * Expr.splice(s) * Expr.splice(t) * Expr.splice(u) * Expr.splice(v) + 1))
            }
            .map(_.build[Int])
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfValScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfValInner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfValInner(implicit intType: Type[Int]): Expr[Int] =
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
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfVarScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfVarInner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfVarInner(implicit intType: Type[Int]): Expr[Int] =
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
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfLazyScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfLazyInner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfLazyInner(implicit intType: Type[Int]): Expr[Int] =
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
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef0ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef0Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef0Inner(implicit intType: Type[Int]): Expr[Int] =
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
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  // format: off
  def testValDefBuilderOfDef1ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef1Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef1Inner(implicit intType: Type[Int]): Expr[Int] =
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
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef2ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef2Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef2Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef2[Int, Int, Int]("d", "a", "b")
            .traverse[MIO, Expr[Int]] { case (_, (a, b)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef3ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef3Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef3Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef3[Int, Int, Int, Int]("d", "a", "b", "c")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef4ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef4Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef4Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef4[Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef5ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef5Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef5Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef5[Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef6ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef6Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef6Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef6[Int, Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e", "f")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e, f)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11), Expr.quote(13))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef7ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef7Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef7Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef7[Int, Int, Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e", "f", "g")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e, f, g)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11), Expr.quote(13), Expr.quote(17))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef8ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef8Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef8Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef8[Int, Int, Int, Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e", "f", "g", "h")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e, f, g, h)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11), Expr.quote(13), Expr.quote(17), Expr.quote(19))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef9ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef9Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef9Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef9[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e", "f", "g", "h", "i")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e, f, g, h, i)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11), Expr.quote(13), Expr.quote(17), Expr.quote(19), Expr.quote(23))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef10ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef10Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef10Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef10[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e", "f", "g", "h", "i", "j")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e, f, g, h, i, j)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11), Expr.quote(13), Expr.quote(17), Expr.quote(19), Expr.quote(23), Expr.quote(29))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef11ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef11Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef11Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef11[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e", "f", "g", "h", "i", "j", "k")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e, f, g, h, i, j, k)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11), Expr.quote(13), Expr.quote(17), Expr.quote(19), Expr.quote(23), Expr.quote(29), Expr.quote(31))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef12ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef12Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef12Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef12[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e", "f", "g", "h", "i", "j", "k", "l")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e, f, g, h, i, j, k, l)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11), Expr.quote(13), Expr.quote(17), Expr.quote(19), Expr.quote(23), Expr.quote(29), Expr.quote(31), Expr.quote(37))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef13ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef13Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef13Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef13[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e", "f", "g", "h", "i", "j", "k", "l", "m")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11), Expr.quote(13), Expr.quote(17), Expr.quote(19), Expr.quote(23), Expr.quote(29), Expr.quote(31), Expr.quote(37), Expr.quote(41))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef14ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef14Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef14Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef14[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11), Expr.quote(13), Expr.quote(17), Expr.quote(19), Expr.quote(23), Expr.quote(29), Expr.quote(31), Expr.quote(37), Expr.quote(41), Expr.quote(43))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef15ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef15Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef15Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef15[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11), Expr.quote(13), Expr.quote(17), Expr.quote(19), Expr.quote(23), Expr.quote(29), Expr.quote(31), Expr.quote(37), Expr.quote(41), Expr.quote(43), Expr.quote(47))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef16ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef16Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef16Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef16[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11), Expr.quote(13), Expr.quote(17), Expr.quote(19), Expr.quote(23), Expr.quote(29), Expr.quote(31), Expr.quote(37), Expr.quote(41), Expr.quote(43), Expr.quote(47), Expr.quote(53))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef17ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef17Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef17Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef17[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11), Expr.quote(13), Expr.quote(17), Expr.quote(19), Expr.quote(23), Expr.quote(29), Expr.quote(31), Expr.quote(37), Expr.quote(41), Expr.quote(43), Expr.quote(47), Expr.quote(53), Expr.quote(59))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef18ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef18Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef18Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef18[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) * Expr.splice(r) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11), Expr.quote(13), Expr.quote(17), Expr.quote(19), Expr.quote(23), Expr.quote(29), Expr.quote(31), Expr.quote(37), Expr.quote(41), Expr.quote(43), Expr.quote(47), Expr.quote(53), Expr.quote(59), Expr.quote(61))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef19ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef19Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef19Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef19[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) * Expr.splice(r) * Expr.splice(s) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11), Expr.quote(13), Expr.quote(17), Expr.quote(19), Expr.quote(23), Expr.quote(29), Expr.quote(31), Expr.quote(37), Expr.quote(41), Expr.quote(43), Expr.quote(47), Expr.quote(53), Expr.quote(59), Expr.quote(61), Expr.quote(67))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef20ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef20Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef20Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef20[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) * Expr.splice(r) * Expr.splice(s) * Expr.splice(t) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11), Expr.quote(13), Expr.quote(17), Expr.quote(19), Expr.quote(23), Expr.quote(29), Expr.quote(31), Expr.quote(37), Expr.quote(41), Expr.quote(43), Expr.quote(47), Expr.quote(53), Expr.quote(59), Expr.quote(61), Expr.quote(67), Expr.quote(71))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef21ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef21Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef21Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef21[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t", "u")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) * Expr.splice(r) * Expr.splice(s) * Expr.splice(t) * Expr.splice(u) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11), Expr.quote(13), Expr.quote(17), Expr.quote(19), Expr.quote(23), Expr.quote(29), Expr.quote(31), Expr.quote(37), Expr.quote(41), Expr.quote(43), Expr.quote(47), Expr.quote(53), Expr.quote(59), Expr.quote(61), Expr.quote(67), Expr.quote(71), Expr.quote(73))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  def testValDefBuilderOfDef22ScopeIssue: Expr[Data] = {
    val result: Expr[Int] = Expr.quote {
      val x: Int = Expr.splice {
        valDefScopeIssueOfDef22Inner(Type.of[Int])
      }
      x
    }
    Expr.quote(Data(Expr.splice(result)))
  }

  private def valDefScopeIssueOfDef22Inner(implicit intType: Type[Int]): Expr[Int] =
    MIO
      .scoped { runSafe =>
        runSafe {
          ValDefBuilder
            .ofDef22[Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int]("d", "a", "b", "c", "d0", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q", "r", "s", "t", "u", "v")
            .traverse[MIO, Expr[Int]] { case (_, (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v)) =>
              MIO.pure(Expr.quote(Expr.splice(a) * Expr.splice(b) * Expr.splice(c) * Expr.splice(d) * Expr.splice(e) * Expr.splice(f) * Expr.splice(g) * Expr.splice(h) * Expr.splice(i) * Expr.splice(j) * Expr.splice(k) * Expr.splice(l) * Expr.splice(m) * Expr.splice(n) * Expr.splice(o) * Expr.splice(p) * Expr.splice(q) * Expr.splice(r) * Expr.splice(s) * Expr.splice(t) * Expr.splice(u) * Expr.splice(v) + 1))
            }
            .map(_.build.use(_(Expr.quote(2), Expr.quote(3), Expr.quote(5), Expr.quote(7), Expr.quote(11), Expr.quote(13), Expr.quote(17), Expr.quote(19), Expr.quote(23), Expr.quote(29), Expr.quote(31), Expr.quote(37), Expr.quote(41), Expr.quote(43), Expr.quote(47), Expr.quote(53), Expr.quote(59), Expr.quote(61), Expr.quote(67), Expr.quote(71), Expr.quote(73), Expr.quote(79))))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(es => throw es.head, identity)

  // format: on

  def testBidirectionalCodecs: Expr[Data] = try {
    implicit val intType: Type[Int] = IntType
    def displayValue(a: Any): String = a match {
      case arr: Array[?] => s"Array(${arr.mkString(", ")})"
      case other         => s"$other"
    }
    def roundtrip[A: ExprCodec](value: A): Data = {
      val encoded = Expr(value)
      val decoded = Expr.unapply(encoded)
      Data.map(
        "encoded" -> Data(encoded.plainPrint),
        "decoded" -> Data(decoded.fold("not decoded")(s => displayValue(s)))
      )
    }
    Expr(
      Data.map(
        "null" -> roundtrip(null),
        "unit" -> roundtrip(()),
        "boolean" -> roundtrip(true),
        "byte" -> roundtrip[Byte](1),
        "short" -> roundtrip[Short](1),
        "int" -> roundtrip(1),
        "long" -> roundtrip(1L),
        "float" -> roundtrip(1.0f),
        "double" -> roundtrip(1.0),
        "char" -> roundtrip('a'),
        "string" -> roundtrip("a"),
        "Class" -> roundtrip(classOf[Int]),
        "ClassTag" -> roundtrip(scala.reflect.classTag[Int]),
        "BigInt" -> roundtrip(BigInt("42")),
        "BigDecimal" -> roundtrip(BigDecimal("3.14")),
        "StringContext" -> roundtrip(StringContext("hello ", " world")),
        "Array[Int]" -> roundtrip(Array[Int](1)),
        "Seq[Int]" -> roundtrip(Seq[Int](1)),
        "List[Int]" -> roundtrip(List[Int](1)),
        "Nil" -> roundtrip(Nil),
        "Vector[Int]" -> roundtrip(Vector[Int](1)),
        "Map[Int, Int]" -> roundtrip(Map[Int, Int](1 -> 1)),
        "Set[Int]" -> roundtrip(Set[Int](1)),
        "Option[Int]" -> roundtrip(Option[Int](1)),
        "Some[Int]" -> roundtrip(Some[Int](1)),
        "None" -> roundtrip(None),
        "Either[Int, Int]" -> roundtrip[Either[Int, Int]](Left[Int, Int](1)),
        "Left[Int, Int]" -> roundtrip(Left[Int, Int](1)),
        "Right[Int, Int]" -> roundtrip(Right[Int, Int](1))
      )
    )
  } catch {
    case NonFatal(e) =>
      e.printStackTrace()
      Environment.reportErrorAndAbort(e.getMessage)
  }

  def testVersionCodecsRoundtrip: Expr[Data] = try {
    def roundtrip[A: ExprCodec](value: A): Data = {
      val encoded = Expr(value)
      val decoded = Expr.unapply(encoded)
      Data(decoded.fold("not decoded")(s => s"$s"))
    }
    Expr(
      Data.map(
        "LanguageVersion" -> roundtrip[LanguageVersion](LanguageVersion.Scala3),
        "Platform" -> roundtrip[Platform](Platform.Jvm),
        "JDKVersion" -> roundtrip(JDKVersion(1, 17)),
        "ScalaVersion" -> roundtrip(ScalaVersion(3, 3, 0)),
        "HearthVersion" -> roundtrip(HearthVersion("0.1.0", LanguageVersion.Scala3, Platform.Jvm))
      )
    )
  } catch {
    case NonFatal(e) =>
      e.printStackTrace()
      Environment.reportErrorAndAbort(e.getMessage)
  }

  def testMatchCaseDirectStyle[A: Type, B: Type](expr: Expr[A]): Expr[B] = {
    import MatchCase.unsafe.*
    val matched = MatchCase.typeMatch[B]("matched")
    val unmatched: MatchCase[Expr[B]] = fp.DirectStyle[MatchCase].scoped { runSafe =>
      val a: Expr[A] = runSafe(MatchCase.typeMatch[A]("unmatched"))
      if (Type[A] <:< Type.of[AnyRef] && Type[B] <:< Type.of[AnyRef]) {
        Expr.quote(Expr.splice(a).asInstanceOf[B])
      } else runtimeFail[B]
    }
    expr.matchOn(matched, unmatched)
  }

  def testMatchCaseDirectStyleScope[A: Type, B: Type](expr: Expr[A]): Expr[B] = {
    import MatchCase.unsafe.*
    import fp.DirectStyle.runSafe
    val matched = MatchCase.typeMatch[B]("matched")
    val unmatched: MatchCase[Expr[B]] = fp.DirectStyle.scope[MatchCase] {
      val a: Expr[A] = runSafe(MatchCase.typeMatch[A]("unmatched"))
      if (Type[A] <:< Type.of[AnyRef] && Type[B] <:< Type.of[AnyRef]) {
        Expr.quote(Expr.splice(a).asInstanceOf[B])
      } else runtimeFail[B]
    }
    expr.matchOn(matched, unmatched)
  }

  /** `runSafe` inside `Expr.splice`, inside `Expr.quote`, inside `DirectStyle.scope`. */
  def testDirectStyleScopeInsideSplice[A: Type](expr: Expr[A]): Expr[Data] = {
    import fp.DirectStyle.runSafe
    val spliced: Option[Expr[String]] = Some(Expr("spliced"))
    fp.DirectStyle
      .scope[Option] {
        Expr.quote(Data(Expr.splice(runSafe(spliced)) + " " + Expr.splice(expr).toString))
      }
      .getOrElse(Expr.quote(Data("<none>")))
  }

  def testValDefsDirectStyleAndClose[A: Type, B: Type](expr: Expr[A]): Expr[B] = {
    val valDefs: ValDefs[Expr[B]] = fp.DirectStyle[ValDefs].scoped { runSafe =>
      val a: Expr[A] = runSafe(ValDefs.createDef(expr, "a"))
      if (Type[A] <:< Type.of[AnyRef] && Type[B] <:< Type.of[AnyRef]) {
        Expr.quote(Expr.splice(a).asInstanceOf[B])
      } else runtimeFail[B]
    }
    valDefs.close
  }

  def testValDefBuilderDirectStyleAndClose[A: Type, B: Type](expr: Expr[A]): Expr[B] = {
    import ValDefBuilder.unsafe.*
    val valDefBuilder =
      fp.DirectStyle[ValDefBuilder[Expr[B], B, *]].scoped { runSafe =>
        val a: Expr[A] = runSafe(ValDefBuilder.ofDef0[B]("a").map(_ => expr))
        if (Type[A] <:< Type.of[AnyRef] && Type[B] <:< Type.of[AnyRef]) {
          Expr.quote(Expr.splice(a).asInstanceOf[B])
        } else runtimeFail[B]
      }
    valDefBuilder.build.close
  }

  def testLambdaBuilderDirectStyle[A: Type](expr: Expr[A]): Expr[Data] = {
    import LambdaBuilder.unsafe.*
    implicit val intType: Type[Int] = IntType
    val lambdaBuilder =
      fp.DirectStyle[LambdaBuilder[Int => *, *]].scoped { runSafe =>
        val a: Expr[Int] = runSafe {
          LambdaBuilder.of1[Int]("a")
        }
        if (Type[A] <:< Type.of[Int]) {
          Expr.quote(Expr.splice(expr.upcast[Int]) + Expr.splice(a))
        } else runtimeFail[Int]
      }
    val lambda: Expr[Int => Int] = lambdaBuilder.buildWith(identity)
    Expr.quote {
      Data(Expr.splice(lambda)(2))
    }
  }

  private val IntType = Type.of[Int]
  private val StringType = Type.of[String]
  private val UnitType = Type.of[Unit]
  private val DataType = Type.of[Data]
  private val IntFunctionType = Type.of[Int => Int]

  private def runtimeFail[A: Type]: Expr[A] = Expr.quote(???)
}

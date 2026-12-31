package hearth
package crossquotes

import hearth.data.Data

@CrossMacroBundle
trait CrossCtorInjectionFixturesImpl extends CrossCtorInjectionFixturesImplGen { this: MacroCommons =>

  def testTypeOfWithImportedCtor1[A: Type]: Expr[Data] = {
    // Mimics CtorLikeOf: the cross-quotes plugin only picks up an imported Type.Ctor1 when its name is one it
    // recognizes, and "Result" is one of them.
    val container = makeCtorResultContainer
    import container.Result

    Expr(
      Data.map(
        "resultOfInt" -> Data(Type.of[Result[Int]].plainPrint),
        "resultOfString" -> Data(Type.of[Result[String]].plainPrint),
        "resultOfA" -> Data(Type.of[Result[A]].plainPrint)
      )
    )
  }

  def testTypeOfWithCtor1Higher: Expr[Data] = {
    val container = makeCtorResultContainer
    import container.Result

    Expr(
      Data.map(
        "functorOfResult" -> Data(Type.of[hearth.fp.Functor[Result]].plainPrint),
        "containerOfResult" -> Data(Type.of[Container[Result]].plainPrint)
      )
    )
  }

  def testIdentityCtor1Untyped: Expr[Data] =
    Expr(
      Data.map(
        "identityCtor1Untyped" -> Data(UntypedType.plainPrint(Type.identityCtor1Untyped))
      )
    )

  /** A Type.CtorN declared as `implicit val`/`implicit def` in the enclosing block (not imported) is found by separate
    * `ValDef`/`DefDef` branches of `CrossQuotesPlugin.blockGivenCandidates` on Scala 3.
    */
  def testTypeOfWithDirectCtorValDef[A: Type]: Expr[Data] = {
    // Created outside this block: otherwise the plugin injects a given that references the val being initialized,
    // which loops forever.
    val optCtor = makeOptionCtor
    val eitherCtor = makeEitherCtor
    implicit val OptionCtor: Type.Ctor1[Option] = optCtor
    implicit def EitherCtor: Type.Ctor2[Either] = eitherCtor
    hearth.fp.ignore(OptionCtor, EitherCtor) // suppress unused warnings on Scala 2
    Expr(
      Data.map(
        "optionOfA" -> Data(Type.of[Option[A]].plainPrint),
        "eitherOfStringAndA" -> Data(Type.of[Either[String, A]].plainPrint)
      )
    )
  }

  protected def makeOptionCtor: Type.Ctor1[Option] = Type.Ctor1.of[Option]

  protected def makeEitherCtor: Type.Ctor2[Either] = Type.Ctor2.of[Either]

  /** A Type.Ctor1 coming from the enclosing method's implicit parameters is found by a different plugin path than an
    * imported or block-local one: `CrossQuotesPlugin.boundGivenCandidates` on Scala 3, `enclosingMethodImplicitTypes`
    * on Scala 2.
    */
  def testTypeOfWithCtor1ContextBound[F[_]](implicit FC: Type.Ctor1[F]): Expr[Data] = {
    hearth.fp.ignore(FC)
    Expr(
      Data.map(
        "fOfInt" -> Data(FC.apply[Int](using Type.of[Int]).plainPrint),
        "fOfString" -> Data(FC.apply[String](using Type.of[String]).plainPrint)
      )
    )
  }

  def testExprQuoteWithCtor1Param[F[_]](implicit FC: Type.Ctor1[F]): Expr[Data] = {
    hearth.fp.ignore(FC)
    Expr.quote {
      val container: Container[F] = new Container[F] {
        override def value: F[String] = null.asInstanceOf[F[String]]
      }
      Data(container.getClass.getSimpleName)
    }
  }

  def testTypeOfWithCtorHKTApplied[F[_]](implicit FC: Type.Ctor1[F]): Expr[Data] = {
    hearth.fp.ignore(FC)
    val fOfInt = Type.of[F[Int]]
    Expr(Data(fOfInt.plainPrint))
  }

  def testTypeOfWithCtorHKTAndTypeParam[F[_], A](implicit FC: Type.Ctor1[F], A: Type[A]): Expr[Data] = {
    hearth.fp.ignore(FC)
    val fOfA = Type.of[F[A]]
    Expr(Data(fOfA.plainPrint))
  }

  def testTypeOfLocalParamInSplice: Expr[Data] =
    Expr.quote {
      def helper[A]: String = Expr.splice {
        hearth.fp.ignore(Type.of[A])
        Expr("ok")
      }
      Data(helper[Int])
    }

  def testSpliceWithMultipleLocalParams: Expr[Data] =
    Expr.quote {
      def combine[A, B]: String = Expr.splice {
        hearth.fp.ignore(Type.of[A], Type.of[B])
        Expr("ok")
      }
      Data(combine[Int, String])
    }

  def testNestedQuoteNoTypeParams: Expr[Data] =
    Expr.quote {
      val greeting: String = Expr.splice {
        Expr.quote("hello")
      }
      Data(greeting)
    }

  /** The inner quote needs a WeakTypeTag for `A` - a type param that only exists in the generated code. */
  def testNestedQuoteWithTypeParam: Expr[Data] =
    Expr.quote {
      def identity[A](a: A): A = Expr.splice {
        Expr.quote(a)
      }
      Data(identity("hello"))
    }

  /** The inner quote needs a WeakTypeTag for `Option[A]` - a concrete type constructor applied to a type param that
    * only exists in the generated code.
    */
  def testNestedQuoteWithAppliedType: Expr[Data] =
    Expr.quote {
      def wrapInOption[A](a: A): Option[A] = Expr.splice {
        Expr.quote(Option(a))
      }
      Data(wrapInOption("hello").toString)
    }

  /** The quote-splice-quote-splice-quote shape type class derivation needs: the innermost quote splices in values
    * captured from the outer quote's scope.
    */
  def testNestedQuoteSpliceComposition: Expr[Data] =
    Expr.quote {
      def applyFn[A, B](a: A, f: A => B): B = Expr.splice {
        val aExpr: Expr[A] = Expr.quote(a)
        val fExpr: Expr[A => B] = Expr.quote(f)
        Expr.quote {
          Expr.splice(fExpr)(Expr.splice(aExpr))
        }
      }
      Data(applyFn("hello", (s: String) => s.length).toString)
    }

  /** Only checks that `Type.of[A]`, `Type.of[B]` and `F` are available in the splice, so `map` is a dummy -
    * testFunctorDerivation builds a real one.
    */
  def testFunctorSkeleton[F[_]](implicit FC: Type.Ctor1[F]): Expr[Data] = {
    hearth.fp.ignore(FC)
    Expr.quote {
      val functor: hearth.fp.Functor[F] = new hearth.fp.Functor[F] {
        def map[A, B](fa: F[A])(f: A => B): F[B] = {
          val _evidence: String = Expr.splice {
            hearth.fp.ignore(Type.of[A], Type.of[B])
            Expr("ok")
          }
          hearth.fp.ignore(_evidence)
          null.asInstanceOf[F[B]]
        }
      }
      hearth.fp.ignore(functor)
      Data("ok")
    }
  }

  def testFunctorDerivation: Expr[Data] =
    Expr.quote {
      val functor: hearth.fp.Functor[List] = new hearth.fp.Functor[List] {
        def map[A, B](fa: List[A])(f: A => B): List[B] = Expr.splice {
          val faExpr: Expr[List[A]] = Expr.quote(fa)
          val fExpr: Expr[A => B] = Expr.quote(f)
          Expr.quote {
            Expr.splice(faExpr).map(Expr.splice(fExpr))
          }
        }
      }
      Data(functor.map(List(1, 2, 3))(_.toString).mkString(", "))
    }

  /** Only the type evidence is built in a helper method: the nested Expr.quote has to stay inline in the splice body,
    * because free types for local type params don't cross into separately created quasiquotes.
    */
  def testFunctorDerivationWithCtor[F[_]](implicit FC: Type.Ctor1[F]): Expr[Data] = {
    hearth.fp.ignore(FC)

    def describeMapping[A, B](implicit A: Type[A], B: Type[B]): Expr[String] = {
      val fOfA = FC.apply[A](using A)
      val fOfB = FC.apply[B](using B)
      Expr(s"${fOfA.plainPrint} => ${fOfB.plainPrint}")
    }

    Expr.quote {
      val functor: hearth.fp.Functor[F] = new hearth.fp.Functor[F] {
        def map[A, B](fa: F[A])(f: A => B): F[B] = Expr.splice {
          val tpeA = Type.of[A]
          val tpeB = Type.of[B]
          val desc: Expr[String] = describeMapping[A, B](tpeA, tpeB)
          Expr.quote {
            hearth.fp.ignore(Expr.splice(desc))
            Expr.splice(Expr.quote(fa)).asInstanceOf[List[A]].map(Expr.splice(Expr.quote(f))).asInstanceOf[F[B]]
          }
        }
      }
      Data(functor.map(List(1, 2, 3).asInstanceOf[F[Int]])(_.toString).asInstanceOf[List[String]].mkString(", "))
    }
  }

  /** `Method.methodsOf[A]` builds trees whose `TypeTree`s may reference the free type symbol `A`; unless
    * `stripFreeTypes` removes them, expansion fails with "Macro expansion contains free type variable A".
    */
  def testSpliceWithMethodsOfLocalParam: Expr[Data] =
    Expr.quote {
      def helper[A]: String = Expr.splice {
        val tpeA = Type.of[A]
        hearth.fp.ignore(Method.methodsOf[A](using tpeA))
        Expr("ok")
      }
      Data(helper[Int])
    }

  def testSpliceWithCaseClassParseLocalParam: Expr[Data] =
    Expr.quote {
      def helper[A]: String = Expr.splice {
        val tpeA = Type.of[A]
        hearth.fp.ignore(Type.prettyPrint[A](using tpeA))
        hearth.fp.ignore(CaseClass.parse[A](using tpeA))
        Expr("ok")
      }
      Data(helper[Int])
    }

  /** The subtypes are declared in an object, so their types have it as a prefix, and they mention the type parameters
    * of `map`, so on Scala 2 they have to be written down as code rather than used as they are.
    */
  def testEnumWithLocalParams[F[_]](implicit FC: Type.Ctor1[F]): Expr[hearth.fp.Functor[F]] = {
    implicit val FunctorF: Type[hearth.fp.Functor[F]] = Type.CtorK1.of[hearth.fp.Functor].apply[F](using FC)
    Expr.quote {
      new hearth.fp.Functor[F] {
        def map[A, B](fa: F[A])(f: A => B): F[B] = Expr.splice {
          mapEnum[F, A, B](FC, Expr.quote(fa), Expr.quote(f))(Type.of[A], Type.of[B])
        }
      }
    }
  }

  private def mapEnum[F[_], A, B](FC: Type.Ctor1[F], fa: Expr[F[A]], f: Expr[A => B])(implicit
      A: Type[A],
      B: Type[B]
  ): Expr[F[B]] = {
    implicit val FA: Type[F[A]] = FC.apply[A]
    implicit val FB: Type[F[B]] = FC.apply[B]
    val targets = Type.directChildren[F[B]].get
    Enum
      .parse[F[A]]
      .toOption
      .get
      .matchOn[hearth.fp.effect.MIO, F[B]](fa) { matched =>
        import matched.{Underlying as Child, value as child}
        val target = targets(Type[Child].shortName)
        import target.Underlying as Target
        (CaseClass.parse[Child].toOption, CaseClass.parse[Target].toOption) match {
          case (Some(from), Some(to)) =>
            val fields = from.caseFieldValuesAt(child)
            to.construct[hearth.fp.effect.MIO](
              new CaseClass.ConstructField[hearth.fp.effect.MIO] {
                def apply(field: Parameter): hearth.fp.effect.MIO[Expr[field.tpe.Underlying]] = {
                  import field.tpe.Underlying as Field
                  val value = fields(field.name)
                  import value.{Underlying as Value, value as valueExpr}
                  hearth.fp.effect.MIO.pure(
                    if (Type[Value] =:= A && Type[Field] =:= B)
                      applyTo[A, B](f, valueExpr.asInstanceOf[Expr[A]]).asInstanceOf[Expr[Field]]
                    else valueExpr.asInstanceOf[Expr[Field]]
                  )
                }
              }
            ).map(result => castTo[Target, F[B]](result.get))
          case _ => hearth.fp.effect.MIO.pure(castTo[Child, F[B]](child))
        }
      }
      .unsafe
      .runSync
      ._2
      .fold(errors => throw errors.head, _.get)
  }

  private def applyTo[A: Type, B: Type](f: Expr[A => B], value: Expr[A]): Expr[B] = Expr.quote {
    Expr.splice(f).apply(Expr.splice(value))
  }

  private def castTo[A: Type, B: Type](value: Expr[A]): Expr[B] = Expr.quote(Expr.splice(value).asInstanceOf[B])

  /** Each `Type.of[G[A]]` and `Type.Ctor1.of[G]` has to mean the same `G`, also when they are in different splices. */
  def testHigherKindedLocalParam: Expr[Data] = Expr.quote {
    def helper[G[_], A](value: G[A]): Data = Expr.splice {
      describeLocalCtor[G, A](Type.Ctor1.of[G], Expr.quote(value))(Type.of[G[A]], Type.of[A])
    }
    helper[Option, Int](Some(1))
  }

  def testLocalParamAsArgument: Expr[Data] = Expr.quote {
    def helper[A <: CharSequence](value: List[A]): Data = Expr.splice {
      describeLocalArgument[List[A], A](Expr.quote(value))(Type.of[List[A]], Type.of[A])
    }
    helper(List("a"))
  }

  private def describeLocalArgument[ListA, A](
      value: Expr[ListA]
  )(implicit ListA: Type[ListA], A: Type[A]): Expr[Data] = {
    val isSame = Type.Ctor1.of[List].unapply(ListA).exists(_.Underlying =:= A)
    val isBounded = A <:< Type.of[CharSequence]
    Expr.quote {
      Data.map(
        "same" -> Data(Expr.splice(Expr(isSame))),
        "bounded" -> Data(Expr.splice(Expr(isBounded))),
        "value" -> Data(Expr.splice(value).toString)
      )
    }
  }

  private def describeLocalCtor[G[_], A](GC: Type.Ctor1[G], value: Expr[G[A]])(implicit
      GA: Type[G[A]],
      A: Type[A]
  ): Expr[Data] = {
    implicit val G: Type.Ctor1[G] = GC
    implicit val AnyType: Type[Any] = Type.of[Any]
    val applied = G.apply[A] =:= GA
    val different = G.apply[Any] =:= GA
    val matched = G.unapply(GA).exists(_.Underlying =:= A)
    val decomposed = Type.decompose1[G[A]].exists { case (ctor, arg) =>
      arg.Underlying =:= A && ctor.asInstanceOf[Type.Ctor1[G]].apply[A] =:= GA
    }
    Expr.quote {
      Data.map(
        "applied" -> Data(Expr.splice(Expr(applied))),
        "applied to another type" -> Data(Expr.splice(Expr(different))),
        "matched" -> Data(Expr.splice(Expr(matched))),
        "decomposed" -> Data(Expr.splice(Expr(decomposed))),
        "value" -> Data(Expr.splice(value).toString)
      )
    }
  }

  /** `Traverse` of a case class whose all fields are of the type `A`. */
  @scala.annotation.nowarn("msg=is never used")
  def testTraverseWithLocalParams[F[_]](implicit FC: Type.Ctor1[F]): Expr[hearth.fp.Traverse[F]] = {
    implicit val TraverseF: Type[hearth.fp.Traverse[F]] = Type.CtorK1.of[hearth.fp.Traverse].apply[F](using FC)
    Expr.quote {
      new hearth.fp.Traverse[F] {
        def traverse[G[_]: hearth.fp.Applicative, A, B](fa: F[A])(f: A => G[B]): G[F[B]] = {
          val applicative = implicitly[hearth.fp.Applicative[G]]
          Expr.splice {
            traverseFields[F, G, A, B](
              FC,
              Type.Ctor1.of[G],
              Expr.quote(fa),
              Expr.quote(f),
              Expr.quote(applicative)
            )(Type.of[A], Type.of[B])
          }
        }
        def parTraverse[G[_]: hearth.fp.Parallel, A, B](fa: F[A])(f: A => G[B]): G[F[B]] = traverse(fa)(f)
      }
    }
  }

  @scala.annotation.nowarn("msg=is never used")
  private def traverseFields[F[_], G[_], A, B](
      FC: Type.Ctor1[F],
      GC: Type.Ctor1[G],
      fa: Expr[F[A]],
      f: Expr[A => G[B]],
      applicative: Expr[hearth.fp.Applicative[G]]
  )(implicit A: Type[A], B: Type[B]): Expr[G[F[B]]] = {
    implicit val F: Type.Ctor1[F] = FC
    implicit val G: Type.Ctor1[G] = GC
    implicit val FA: Type[F[A]] = F.apply[A]
    implicit val FB: Type[F[B]] = F.apply[B]
    implicit val GB: Type[G[B]] = G.apply[B]
    implicit val GFB: Type[G[F[B]]] = G.apply[F[B]]
    val from = CaseClass.parse[F[A]].toOption.get
    val to = CaseClass.parse[F[B]].toOption.get
    val fields = from.caseFieldValuesAt(fa).toList
    val List(first, second) = fields.map { case (_, field) =>
      val value = field.value.asInstanceOf[Expr[A]]
      Expr.quote(Expr.splice(f).apply(Expr.splice(value)))
    }
    val construct = LambdaBuilder.of2[B, B]("first", "second").buildWith[F[B]] { case (b1, b2) =>
      import hearth.fp.instances.*
      val values = fields.map(_._1).zip(List(b1, b2)).toMap
      to.construct[hearth.fp.Id]((field: Parameter) => values(field.name).as_??).get
    }
    Expr.quote {
      Expr.splice(applicative).map2[B, B, F[B]](Expr.splice(first), Expr.splice(second))(Expr.splice(construct))
    }
  }

  def testCtorK1Of: Expr[Data] = {
    import hearth.examples.kinds.HigherKinded1
    val hk1Ctor: Type.CtorK1[HigherKinded1] = Type.CtorK1.of[HigherKinded1]
    val optionCtor = Type.Ctor1.of[Option]
    val applied = hk1Ctor.apply[Option](using optionCtor)
    val unapplyResult = hk1Ctor.unapply(applied)
    Expr(
      Data.map(
        "applied" -> Data(applied.plainPrint),
        "unapplyIsDefined" -> Data(unapplyResult.isDefined.toString),
        "asUntyped" -> Data(UntypedType.plainPrint(hk1Ctor.asUntyped))
      )
    )
  }

  def testCtorK1FromUntyped: Expr[Data] = {
    import hearth.examples.kinds.HigherKinded1
    val original = Type.CtorK1.of[HigherKinded1]
    val untyped = original.asUntyped
    val roundtripped = Type.CtorK1.fromUntyped[HigherKinded1](untyped)
    val optionCtor = Type.Ctor1.of[Option]
    val applied = roundtripped.apply[Option](using optionCtor)
    Expr(
      Data.map(
        "applied" -> Data(applied.plainPrint),
        "unapplyMatch" -> Data(roundtripped.unapply(applied).isDefined.toString),
        "unapplyNoMatch" -> Data(roundtripped.unapply(Type.of[String]).isDefined.toString)
      )
    )
  }

  def testTypeOfWithCtorK1ContextBound[F[_[_]]](implicit FK: Type.CtorK1[F]): Expr[Data] = {
    hearth.fp.ignore(FK)
    val optionCtor = Type.Ctor1.of[Option]
    val fOfOption = FK.apply[Option](using optionCtor)
    Expr(
      Data.map(
        "fOfOption" -> Data(fOfOption.plainPrint)
      )
    )
  }

  def testExprQuoteWithCtorK1Param[F[_[_]]](implicit FK: Type.CtorK1[F]): Expr[Data] = {
    hearth.fp.ignore(FK)
    Expr.quote {
      val c: ContainerK1[F] = new ContainerK1[F] {
        override def value: String = "ctorK1 works"
      }
      Data(c.value)
    }
  }

}

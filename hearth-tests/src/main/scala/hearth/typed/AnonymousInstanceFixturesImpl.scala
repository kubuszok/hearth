package hearth
package typed

import hearth.data.Data

@CrossMacroBundle
trait AnonymousInstanceFixturesImpl { this: MacroCommons =>

  def testAnonymousInstanceParseWithMixinsOf[A: Type, M1: Type]: Expr[Data] =
    testAnonymousInstanceParseWithMixins[A](Type[M1].as_??)
  def testAnonymousInstanceConstructWithMixinsOf[A: Type, M1: Type]: Expr[String] =
    testAnonymousInstanceConstructWithMixins[A](Type[M1].as_??)
  def testAnonymousInstanceConstructNoOverridesWithMixinsOf[A: Type, M1: Type]: Expr[String] =
    testAnonymousInstanceConstructNoOverridesWithMixins[A](Type[M1].as_??)
  def testAnonymousInstanceClassifiedMethodsWithMixinsOf[A: Type, M1: Type]: Expr[Data] =
    testAnonymousInstanceClassifiedMethodsWithMixins[A](Type[M1].as_??)

  private val intTypeAI: Type[Int] = Type.of[Int]
  private val stringTypeAI: Type[String] = Type.of[String]
  private val booleanTypeAI: Type[Boolean] = Type.of[Boolean]
  private val traitWithConcreteMethodTypeAI: Type[examples.anonymous_instances.TraitWithConcreteMethod] =
    Type.of[examples.anonymous_instances.TraitWithConcreteMethod]
  private val genericParentOfStringTypeAI: Type[examples.anonymous_instances.GenericParent[String]] =
    Type.of[examples.anonymous_instances.GenericParent[String]]

  private val jvmInheritedMethodNames: Set[String] = Set(
    "clone",
    "equals",
    "finalize",
    "hashCode",
    "toString",
    "getClass",
    "notify",
    "notifyAll",
    "wait",
    "eq",
    "ne",
    "==",
    "!=",
    "##",
    "asInstanceOf",
    "isInstanceOf",
    "synchronized"
  )

  def testAnonymousInstanceParse[A: Type]: Expr[Data] = Expr {
    AnonymousInstance.parse[A] match {
      case ClassViewResult.Compatible(ai) =>
        Data.map(
          "result" -> Data("compatible"),
          "classParent" -> Data(ai.classParent.map(_._1.plainPrint).getOrElse("<none>")),
          "traitParents" -> Data(ai.traitParents.map(_.plainPrint).mkString(", ")),
          "mustOverride" -> Data(ai.mustOverride.map(_.method.name).mkString(", ")),
          "mayOverride" -> Data(
            ai.mayOverride.filterNot(cm => jvmInheritedMethodNames(cm.method.name)).map(_.method.name).mkString(", ")
          ),
          "cannotOverride" -> Data(
            ai.cannotOverride.filterNot(cm => jvmInheritedMethodNames(cm.method.name)).map(_.method.name).mkString(", ")
          ),
          "diamondConflicts" -> Data(ai.diamondConflicts.map(_.method.name).mkString(", "))
        )
      case ClassViewResult.Incompatible(reason) =>
        Data.map(
          "result" -> Data("incompatible"),
          "reason" -> Data(reason)
        )
    }
  }

  def testAnonymousInstanceParseWithMixins[A: Type](mixin1: ??): Expr[Data] = Expr {
    AnonymousInstance.parseWithMixins[A](List(mixin1)) match {
      case ClassViewResult.Compatible(ai) =>
        Data.map(
          "result" -> Data("compatible"),
          "classParent" -> Data(ai.classParent.map(_._1.plainPrint).getOrElse("<none>")),
          "traitParents" -> Data(ai.traitParents.map(_.plainPrint).mkString(", ")),
          "mustOverride" -> Data(ai.mustOverride.map(_.method.name).mkString(", ")),
          "mayOverride" -> Data(
            ai.mayOverride.filterNot(cm => jvmInheritedMethodNames(cm.method.name)).map(_.method.name).mkString(", ")
          ),
          "cannotOverride" -> Data(
            ai.cannotOverride.filterNot(cm => jvmInheritedMethodNames(cm.method.name)).map(_.method.name).mkString(", ")
          ),
          "diamondConflicts" -> Data(ai.diamondConflicts.map(_.method.name).mkString(", ")),
          "constructorCount" -> Data(ai.classParent.map(_._2.size).getOrElse(0))
        )
      case ClassViewResult.Incompatible(reason) =>
        Data.map(
          "result" -> Data("incompatible"),
          "reason" -> Data(reason)
        )
    }
  }

  def testAnonymousInstanceConstruct[A: Type]: Expr[String] = {
    implicit val IntType: Type[Int] = intTypeAI
    implicit val StringType: Type[String] = stringTypeAI
    implicit val BooleanType: Type[Boolean] = booleanTypeAI

    AnonymousInstance.parse[A] match {
      case ClassViewResult.Compatible(ai) =>
        constructWithDefaults(ai)
      case ClassViewResult.Incompatible(reason) =>
        Expr(s"incompatible: $reason")
    }
  }

  /** Every override's body names its return type (`(null: Any).asInstanceOf[R]`), as a mock's stub does. */
  def testAnonymousInstanceConstructNamingReturnTypes[A: Type]: Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    def stub[R: Type]: Expr[R] = Expr.quote((null: Any).asInstanceOf[R])
    AnonymousInstance.parse[A] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = (ai.mustOverride ++ ai.diamondConflicts).map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? = {
              import ctx.returnType.Underlying as R
              stub[R].as_??
            }
          }
        }.toMap
        constructAndSplice(ai, None, Map.empty, overrides)
      case ClassViewResult.Incompatible(reason) =>
        Expr(s"incompatible: $reason")
    }
  }

  def testAnonymousInstanceConstructWithMixins[A: Type](mixin1: ??): Expr[String] = {
    implicit val IntType: Type[Int] = intTypeAI
    implicit val StringType: Type[String] = stringTypeAI
    implicit val BooleanType: Type[Boolean] = booleanTypeAI

    AnonymousInstance.parseWithMixins[A](List(mixin1)) match {
      case ClassViewResult.Compatible(ai) =>
        constructWithDefaults(ai)
      case ClassViewResult.Incompatible(reason) =>
        Expr(s"incompatible: $reason")
    }
  }

  def testAnonymousInstanceConstructWithCtorIndex[A: Type](ctorIndex: Expr[Int]): Expr[String] = {
    implicit val IntType: Type[Int] = intTypeAI
    implicit val StringType: Type[String] = stringTypeAI
    implicit val BooleanType: Type[Boolean] = booleanTypeAI

    val idx = ctorIndex match {
      case Expr(i) => i
      case _       => 0
    }

    AnonymousInstance.parse[A] match {
      case ClassViewResult.Compatible(ai) =>
        val ctor = ai.classParent.flatMap(_._2.lift(idx))
        val ctorArgs: Arguments = ctor match {
          case Some(c) => buildDefaultCtorArgs(c)
          case None    => Map.empty
        }
        val overrides = buildDefaultOverrides(ai)
        constructAndSplice(ai, ctor, ctorArgs, overrides)
      case ClassViewResult.Incompatible(reason) =>
        Expr(s"incompatible: $reason")
    }
  }

  def testAnonymousInstanceParseInaccessible: Expr[Data] = {
    val inaccessible =
      UntypedType.fromClassName("hearth.examples.anonymous_instances.PackagePrivateTrait").as_??
    import inaccessible.Underlying as Inaccessible
    AnonymousInstance.parse[Inaccessible] match {
      case ClassViewResult.Compatible(_) =>
        Expr(Data.map("result" -> Data("compatible")))
      case ClassViewResult.Incompatible(reason) =>
        Expr(Data.map("result" -> Data("incompatible"), "reason" -> Data(reason)))
    }
  }

  def testAnonymousInstanceConstructNoOverrides[A: Type]: Expr[String] = {
    implicit val IntType: Type[Int] = intTypeAI
    implicit val StringType: Type[String] = stringTypeAI
    implicit val BooleanType: Type[Boolean] = booleanTypeAI

    AnonymousInstance.parse[A] match {
      case ClassViewResult.Compatible(ai) =>
        val ctor = ai.classParent.flatMap(_._2.headOption)
        val ctorArgs: Arguments = ctor match {
          case Some(c) => buildDefaultCtorArgs(c)
          case None    => Map.empty
        }
        constructAndSplice(ai, ctor, ctorArgs, Map.empty)
      case ClassViewResult.Incompatible(reason) =>
        Expr(s"incompatible: $reason")
    }
  }

  def testAnonymousInstanceConstructNoOverridesWithMixins[A: Type](mixin1: ??): Expr[String] = {
    implicit val IntType: Type[Int] = intTypeAI
    implicit val StringType: Type[String] = stringTypeAI
    implicit val BooleanType: Type[Boolean] = booleanTypeAI

    AnonymousInstance.parseWithMixins[A](List(mixin1)) match {
      case ClassViewResult.Compatible(ai) =>
        val ctor = ai.classParent.flatMap(_._2.headOption)
        val ctorArgs: Arguments = ctor match {
          case Some(c) => buildDefaultCtorArgs(c)
          case None    => Map.empty
        }
        constructAndSplice(ai, ctor, ctorArgs, Map.empty)
      case ClassViewResult.Incompatible(reason) =>
        Expr(s"incompatible: $reason")
    }
  }

  def testAnonymousInstanceConstructOverridingFinal[A: Type](finalMethodName: Expr[String]): Expr[String] = {
    implicit val IntType: Type[Int] = intTypeAI
    implicit val StringType: Type[String] = stringTypeAI
    implicit val BooleanType: Type[Boolean] = booleanTypeAI

    val name = Expr
      .unapply(finalMethodName)
      .getOrElse(
        Environment.reportErrorAndAbort(s"Method name must be a string literal, got ${finalMethodName.prettyPrint}")
      )

    AnonymousInstance.parse[A] match {
      case ClassViewResult.Compatible(ai) =>
        val finalOverrides: Map[UntypedMethod, OverrideBody] = ai.cannotOverride.collect {
          case cm if cm.method.name == name =>
            cm.method.asUntyped -> new OverrideBody {
              def apply(ctx: OverrideContext): Expr_?? = {
                import ctx.returnType.Underlying as R
                if (Type[R] <:< Type[Int]) Expr(0).as_??
                else if (Type[R] <:< Type[String]) Expr("stub").as_??
                else if (Type[R] <:< Type[Boolean]) Expr(false).as_??
                else Expr.quote(null.asInstanceOf[R]).as_??
              }
            }
        }.toMap
        if (finalOverrides.isEmpty)
          Environment.reportErrorAndAbort(s"No final (CannotOverride) method named $name found")
        val overrides = buildDefaultOverrides(ai) ++ finalOverrides
        val ctor = ai.classParent.flatMap(_._2.headOption)
        val ctorArgs: Arguments = ctor match {
          case Some(c) => buildDefaultCtorArgs(c)
          case None    => Map.empty
        }
        constructAndSplice(ai, ctor, ctorArgs, overrides)
      case ClassViewResult.Incompatible(reason) =>
        Expr(s"incompatible: $reason")
    }
  }

  /** On Scala 2 a premature `c.typecheck` of the generated `new ... { ... }` tree breaks an override body that splices
    * an expression captured at the call site (a reference to a local val).
    */
  def testAnonymousInstanceCapturedOverride(captured: Expr[String]): Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val TraitType: Type[examples.anonymous_instances.TraitWithConcreteMethod] =
      traitWithConcreteMethodTypeAI

    AnonymousInstance.parse[examples.anonymous_instances.TraitWithConcreteMethod] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? =
              Expr.quote(Expr.splice(captured) + "!").as_??
          }
        }.toMap
        ai.construct(None, Map.empty, overrides) match {
          case Right(constructed) =>
            Expr.quote {
              Expr.splice(constructed).abstractMethod
            }
          case Left(errors) =>
            Expr(s"errors: ${errors.toVector.mkString("; ")}")
        }
      case ClassViewResult.Incompatible(reason) =>
        Expr(s"incompatible: $reason")
    }
  }

  /** The cats-tagless pattern: the instance is constructed inside `Expr.splice`, and its override body references a
    * lambda parameter bound by the enclosing [[Expr.quote]]. A premature `c.typecheck` of the generated `new` tree
    * cannot resolve such a reference (the binding only exists in the quote under construction), so construct must keep
    * the tree untyped until final splicing.
    */
  def testAnonymousInstanceOverrideReferencingQuoteParam: Expr[String => String] =
    Expr.quote { (prefix: String) =>
      val _ = prefix
      Expr.splice {
        buildInstanceReturning(Expr.quote(prefix))
      }
    }

  private def buildInstanceReturning(prefixExpr: Expr[String]): Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val TraitType: Type[examples.anonymous_instances.TraitWithConcreteMethod] =
      traitWithConcreteMethodTypeAI

    AnonymousInstance.parse[examples.anonymous_instances.TraitWithConcreteMethod] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? =
              Expr.quote(Expr.splice(prefixExpr) + "!").as_??
          }
        }.toMap
        ai.construct(None, Map.empty, overrides) match {
          case Right(constructed) =>
            Expr.quote {
              Expr.splice(constructed).abstractMethod
            }
          case Left(errors) =>
            Expr(s"errors: ${errors.toVector.mkString("; ")}")
        }
      case ClassViewResult.Incompatible(reason) =>
        Expr(s"incompatible: $reason")
    }
  }

  /** Derives an instance inside `Expr.splice` with an override body built in a `ValDefs.createVal` scope, as a real
    * derivation would. On Scala 3 the created val must be owned by the nested method, not the macro-entry splice, or
    * `-Xcheck-macros` aborts with "Block contains definition with different owners". Deriving TWO instances in one
    * expansion also checks that splice scoping does not leak from one to the other.
    */
  def testAnonymousInstanceValDefBodyInSplice: Expr[String] =
    Expr.quote {
      val outer = "base"
      Expr.splice {
        buildInstanceWithValDefBody(Expr.quote(outer), "-one")
      }
    }

  def testAnonymousInstanceTwoValDefInstancesInSplice: Expr[String] =
    Expr.quote {
      val outer = "base"
      Expr.splice {
        buildTwoInstancesWithValDefBody(Expr.quote(outer))
      }
    }

  private def buildTwoInstancesWithValDefBody(captured: Expr[String]): Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    val first = buildInstanceWithValDefBody(captured, "-one")
    val second = buildInstanceWithValDefBody(captured, "-two")
    Expr.quote(Expr.splice(first) + "|" + Expr.splice(second))
  }

  private def buildInstanceWithValDefBody(captured: Expr[String], suffix: String): Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val TraitType: Type[examples.anonymous_instances.TraitWithConcreteMethod] =
      traitWithConcreteMethodTypeAI
    val suffixExpr = Expr(suffix)
    AnonymousInstance.parse[examples.anonymous_instances.TraitWithConcreteMethod] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? = {
              // DirectStyle runs the continuation on a DirectStyleExecutor thread, like a real derivation; together
              // with construction inside a splice and two instances, it is what trips the -Xcheck-macros scope checker.
              val vd: ValDefs[Expr[String]] = fp.DirectStyle[ValDefs].scoped { runSafe =>
                val c: Expr[String] = runSafe(ValDefs.createVal(captured, "captured"))
                Expr.quote(Expr.splice(c) + Expr.splice(suffixExpr))
              }
              vd.close.as_??
            }
          }
        }.toMap
        ai.construct(None, Map.empty, overrides) match {
          case Right(constructed) =>
            Expr.quote {
              Expr.splice(constructed).abstractMethod
            }
          case Left(errors) =>
            Expr(s"errors: ${errors.toVector.mkString("; ")}")
        }
      case ClassViewResult.Incompatible(reason) =>
        Expr(s"incompatible: $reason")
    }
  }

  /** The override of `transform(s: String)` returns whether the type its body sees for `s` conforms to `String` (Scala
    * 3 gives the singleton type of the parameter) and is not `Nothing`.
    */
  def testAnonymousInstanceOverrideParameterTypes: Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val ParentType: Type[examples.anonymous_instances.GenericParent[String]] =
      genericParentOfStringTypeAI

    AnonymousInstance.parse[examples.anonymous_instances.GenericParent[String]] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? =
              Expr(
                ctx.parameters
                  .map(p =>
                    s"<: String: ${p.Underlying <:< Type[String]}, Nothing: ${p.Underlying =:= Type.of[Nothing]}"
                  )
                  .mkString(", ")
              ).as_??
          }
        }.toMap
        ai.construct(None, Map.empty, overrides) match {
          case Right(constructed) =>
            Expr.quote(Expr.splice(constructed).transform("echo"))
          case Left(errors) =>
            Expr(s"errors: ${errors.toVector.mkString("; ")}")
        }
      case ClassViewResult.Incompatible(reason) =>
        Expr(s"incompatible: $reason")
    }
  }

  def testAnonymousInstanceOverrideUsingParams(captured: Expr[String]): Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val ParentType: Type[examples.anonymous_instances.GenericParent[String]] =
      genericParentOfStringTypeAI

    AnonymousInstance.parse[examples.anonymous_instances.GenericParent[String]] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? =
              if (cm.method.name == "transform") ctx.parameters.head
              else Expr.quote(Expr.splice(captured) + "!").as_??
          }
        }.toMap
        ai.construct(None, Map.empty, overrides) match {
          case Right(constructed) =>
            Expr.quote {
              val instance = Expr.splice(constructed)
              instance.value + " " + instance.transform("echo")
            }
          case Left(errors) =>
            Expr(s"errors: ${errors.toVector.mkString("; ")}")
        }
      case ClassViewResult.Incompatible(reason) =>
        Expr(s"incompatible: $reason")
    }
  }

  /** Each overload gets a distinct body, so overrides collapsed into a single method by name would show in the result.
    */
  def testAnonymousInstanceConstructOverloads: Expr[String] = {
    implicit val IntType: Type[Int] = intTypeAI
    implicit val StringType: Type[String] = stringTypeAI
    implicit val OverloadsType: Type[examples.anonymous_instances.TraitWithOverloads] =
      Type.of[examples.anonymous_instances.TraitWithOverloads]

    AnonymousInstance.parse[examples.anonymous_instances.TraitWithOverloads] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? = {
              import ctx.returnType.Underlying as R
              val paramTypes = cm.method.totalParameters.flatten.toList.map { case (_, p) => p.tpe.plainPrint }
              val tag =
                if (paramTypes == List("scala.Int")) "int->string"
                else if (paramTypes == List("java.lang.String")) 1
                else if (paramTypes == List("scala.Int", "scala.Int")) 2
                else "?"
              if (Type[R] <:< Type[String]) Expr(tag.toString).as_??
              else Expr(tag.asInstanceOf[Int]).as_??
            }
          }
        }.toMap
        ai.construct(None, Map.empty, overrides) match {
          case Right(constructed) =>
            Expr.quote {
              val inst = Expr.splice(constructed)
              inst.overloaded(0) + "|" + inst.overloaded("x").toString + "|" + inst.overloaded(0, 0).toString
            }
          case Left(errors) =>
            Expr(s"errors: ${errors.toVector.mkString("; ")}")
        }
      case ClassViewResult.Incompatible(reason) =>
        Expr(s"incompatible: $reason")
    }
  }

  def testAnonymousInstanceConstructGeneric: Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val GenericType: Type[examples.anonymous_instances.TraitWithGenericMethod] =
      Type.of[examples.anonymous_instances.TraitWithGenericMethod]

    AnonymousInstance.parse[examples.anonymous_instances.TraitWithGenericMethod] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? =
              ctx.parameters.head
          }
        }.toMap
        ai.construct(None, Map.empty, overrides) match {
          case Right(constructed) =>
            Expr.quote {
              val inst = Expr.splice(constructed)
              inst.identity("hello") + "|" + inst.identity(42).toString
            }
          case Left(errors) =>
            Expr(s"errors: ${errors.toVector.mkString("; ")}")
        }
      case ClassViewResult.Incompatible(reason) =>
        Expr(s"incompatible: $reason")
    }
  }

  def testAnonymousInstanceConstructGenericConcreteReturn: Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val GenericType: Type[examples.anonymous_instances.TraitWithGenericConcreteReturn] =
      Type.of[examples.anonymous_instances.TraitWithGenericConcreteReturn]

    AnonymousInstance.parse[examples.anonymous_instances.TraitWithGenericConcreteReturn] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? = {
              import ctx.returnType.Underlying as R
              // returnType MUST be String here, not Any — otherwise this branch is not taken and the body is
              // typed `Any`, which fails to override a method declared to return String.
              if (Type[R] =:= Type[String]) Expr("described").as_??
              else Expr(s"wrong-return-type: ${Type[R].plainPrint}").as_??
            }
          }
        }.toMap
        ai.construct(None, Map.empty, overrides) match {
          case Right(constructed) =>
            Expr.quote {
              val inst = Expr.splice(constructed)
              inst.describe("hello") + "|" + inst.describe(42)
            }
          case Left(errors) =>
            Expr(s"errors: ${errors.toVector.mkString("; ")}")
        }
      case ClassViewResult.Incompatible(reason) =>
        Expr(s"incompatible: $reason")
    }
  }

  /** `emptyList[T]: List[T]` has no value parameters, so `ctx.typeParameters` is the only way to name `T`. */
  def testAnonymousInstanceConstructGenericFactory: Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val FactoryType: Type[examples.anonymous_instances.TraitWithGenericFactory] =
      Type.of[examples.anonymous_instances.TraitWithGenericFactory]

    AnonymousInstance.parse[examples.anonymous_instances.TraitWithGenericFactory] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? = {
              val tParam = ctx.typeParameters.head
              import tParam.Underlying as T
              implicit val listOfT: Type[List[T]] = Type.of[List[T]]
              Expr.quote(List.empty[T]).as_??
            }
          }
        }.toMap
        ai.construct(None, Map.empty, overrides) match {
          case Right(constructed) =>
            Expr.quote {
              val inst = Expr.splice(constructed)
              inst.emptyList[String].mkString("[", ",", "]") + "|" + inst.emptyList[Int].sum.toString
            }
          case Left(errors) =>
            Expr(s"errors: ${errors.toVector.mkString("; ")}")
        }
      case ClassViewResult.Incompatible(reason) =>
        Expr(s"incompatible: $reason")
    }
  }

  /** A symbolic member has to be synthesized under its encoded name (`$plus`) to override `+`. */
  def testAnonymousInstanceConstructSymbolic: Expr[String] = {
    implicit val OpsType: Type[examples.anonymous_instances.TraitWithSymbolicMethod] =
      Type.of[examples.anonymous_instances.TraitWithSymbolicMethod]

    AnonymousInstance.parse[examples.anonymous_instances.TraitWithSymbolicMethod] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? = ctx.parameters.head
          }
        }.toMap
        ai.construct(None, Map.empty, overrides) match {
          case Right(constructed) =>
            Expr.quote {
              val inst = Expr.splice(constructed)
              (inst + 41).toString
            }
          case Left(errors) => Expr(s"errors: ${errors.toVector.mkString("; ")}")
        }
      case ClassViewResult.Incompatible(reason) => Expr(s"incompatible: $reason")
    }
  }

  /** Unless the override keeps the trailing clause implicit, it does not match `run` and the member stays abstract. */
  def testAnonymousInstanceConstructImplicitParam: Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val RunType: Type[examples.anonymous_instances.TraitWithImplicitParam] =
      Type.of[examples.anonymous_instances.TraitWithImplicitParam]

    AnonymousInstance.parse[examples.anonymous_instances.TraitWithImplicitParam] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? = {
              val cmdE = ctx.parameters.head
              val cfgE = ctx.parameters(1)
              import cmdE.Underlying as Cmd
              import cfgE.Underlying as Cfg
              Expr
                .quote(Expr.splice(cmdE.value: Expr[Cmd]).toString + Expr.splice(cfgE.value: Expr[Cfg]).toString)
                .as_??
            }
          }
        }.toMap
        ai.construct(None, Map.empty, overrides) match {
          case Right(constructed) =>
            Expr.quote {
              implicit val cfg: Int = 7
              val inst = Expr.splice(constructed)
              inst.run("go")
            }
          case Left(errors) => Expr(s"errors: ${errors.toVector.mkString("; ")}")
        }
      case ClassViewResult.Incompatible(reason) => Expr(s"incompatible: $reason")
    }
  }

  /** An abstract `val` cannot be overridden by a `def`, so a `val` member has to be synthesized. */
  def testAnonymousInstanceConstructAbstractVal: Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val HasValType: Type[examples.anonymous_instances.TraitWithAbstractVal] =
      Type.of[examples.anonymous_instances.TraitWithAbstractVal]

    AnonymousInstance.parse[examples.anonymous_instances.TraitWithAbstractVal] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? = Expr("the-val").as_??
          }
        }.toMap
        ai.construct(None, Map.empty, overrides) match {
          case Right(constructed) =>
            Expr.quote {
              val inst = Expr.splice(constructed)
              inst.abstractVal
            }
          case Left(errors) => Expr(s"errors: ${errors.toVector.mkString("; ")}")
        }
      case ClassViewResult.Incompatible(reason) => Expr(s"incompatible: $reason")
    }
  }

  /** The override's `this.type` has to refer to the synthesized subtype, or returning `ctx.self` does not typecheck. */
  def testAnonymousInstanceConstructThisType: Expr[String] = {
    implicit val IntType: Type[Int] = intTypeAI
    implicit val ChainType: Type[examples.anonymous_instances.TraitWithThisTypeReturn] =
      Type.of[examples.anonymous_instances.TraitWithThisTypeReturn]

    AnonymousInstance.parse[examples.anonymous_instances.TraitWithThisTypeReturn] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? =
              // The fluent-mock pattern: a `this.type` method must return `self`; an ordinary method must return a
              // real value. `returnsThisType` is the only signal that distinguishes them (the resolved `returnType`
              // cannot). A wrong flag is a compile error here (self isn't an Int; 7 isn't a this.type).
              if (ctx.returnsThisType) ctx.self
              else Expr(7).as_??
          }
        }.toMap
        ai.construct(None, Map.empty, overrides) match {
          case Right(constructed) =>
            Expr.quote {
              val inst = Expr.splice(constructed)
              (inst.chain eq inst).toString + "|" + inst.sibling.toString
            }
          case Left(errors) => Expr(s"errors: ${errors.toVector.mkString("; ")}")
        }
      case ClassViewResult.Incompatible(reason) => Expr(s"incompatible: $reason")
    }
  }

  private def constructWithDefaults[A: Type](ai: AnonymousInstance[A])(implicit
      IntType: Type[Int],
      StringType: Type[String],
      BooleanType: Type[Boolean]
  ): Expr[String] = {
    val ctor = ai.classParent.flatMap(_._2.headOption)
    val ctorArgs: Arguments = ctor match {
      case Some(c) => buildDefaultCtorArgs(c)
      case None    => Map.empty
    }
    val overrides = buildDefaultOverrides(ai)
    constructAndSplice(ai, ctor, ctorArgs, overrides)
  }

  private def constructAndSplice[A: Type](
      ai: AnonymousInstance[A],
      ctor: Option[Method],
      ctorArgs: Arguments,
      overrides: Map[UntypedMethod, OverrideBody]
  )(implicit StringType: Type[String]): Expr[String] =
    ai.construct(ctor, ctorArgs, overrides) match {
      case Right(constructed) =>
        Expr.quote {
          val _ = Expr.splice(constructed)
          "success"
        }
      case Left(errors) =>
        Expr(s"errors: ${errors.toVector.mkString("; ")}")
    }

  private def buildDefaultCtorArgs(c: Method)(implicit
      IntType: Type[Int],
      StringType: Type[String],
      BooleanType: Type[Boolean]
  ): Arguments =
    c.totalParameters.flatten.toList.map { case (name, param) =>
      import param.tpe.Underlying as P
      if (Type[P] <:< Type[Int]) name -> Expr(0).as_??
      else if (Type[P] <:< Type[String]) name -> Expr("").as_??
      else name -> Expr.quote(null.asInstanceOf[P]).as_??
    }.toMap

  private def buildDefaultOverrides[A: Type](ai: AnonymousInstance[A])(implicit
      IntType: Type[Int],
      StringType: Type[String],
      BooleanType: Type[Boolean]
  ): Map[UntypedMethod, OverrideBody] =
    (ai.mustOverride ++ ai.diamondConflicts).map { cm =>
      cm.method.asUntyped -> new OverrideBody {
        def apply(ctx: OverrideContext): Expr_?? = {
          import ctx.returnType.Underlying as R
          if (Type[R] <:< Type[Int]) Expr(0).as_??
          else if (Type[R] <:< Type[String]) Expr("stub").as_??
          else if (Type[R] <:< Type[Boolean]) Expr(false).as_??
          // `null.asInstanceOf[R]` would name `R` through the path it was imported from, which does not exist in
          // the generated code on Scala 2.
          else Expr.quote(null).asInstanceOf[Expr[R]].as_??
        }
      }
    }.toMap

  def testAnonymousInstanceClassifiedMethodsWithMixins[A: Type](mixin1: ??): Expr[Data] = Expr {
    AnonymousInstance.parseWithMixins[A](List(mixin1)) match {
      case ClassViewResult.Compatible(ai) =>
        Data(
          ai.classifiedMethods
            .filterNot(cm => jvmInheritedMethodNames(cm.method.name))
            .map(cm => Data(s"${cm.method.name}: ${cm.classification} @ ${cm.declaredIn.plainPrint}"))
        )
      case ClassViewResult.Incompatible(reason) => Data(s"incompatible: $reason")
    }
  }

  def testAnonymousInstanceConstructWithoutConstructor[A: Type]: Expr[String] = {
    implicit val IntType: Type[Int] = intTypeAI
    implicit val StringType: Type[String] = stringTypeAI
    implicit val BooleanType: Type[Boolean] = booleanTypeAI

    AnonymousInstance.parse[A] match {
      case ClassViewResult.Compatible(ai) =>
        constructAndSplice(ai, None, Map.empty, buildDefaultOverrides(ai))
      case ClassViewResult.Incompatible(reason) =>
        Expr(s"incompatible: $reason")
    }
  }

  /** The override returns its by-name argument, so the runtime result shows the argument reached the body. */
  def testAnonymousInstanceConstructByName: Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val ByNameType: Type[examples.classesedge.AITraitWithByName] =
      Type.of[examples.classesedge.AITraitWithByName]

    AnonymousInstance.parse[examples.classesedge.AITraitWithByName] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? = ctx.parameters.head
          }
        }.toMap
        ai.construct(None, Map.empty, overrides) match {
          case Right(constructed) =>
            Expr.quote {
              val inst = Expr.splice(constructed)
              inst.lazily(41).toString
            }
          case Left(errors) => Expr(s"errors: ${errors.toVector.mkString("; ")}")
        }
      case ClassViewResult.Incompatible(reason) => Expr(s"incompatible: $reason")
    }
  }

  /** Builds `new A { override def m[..](..)(..) = source.m[..](..)(..) }` for every abstract method, passing each
    * override's type and value parameters on to the source's method with [[Method.fold]].
    *
    * Each step gets all of the override's arguments, as a derivation that does not track clauses would pass them, and
    * the expected type of every parameter of the step is checked before the arguments are passed.
    */
  /** Forwards every abstract method to `source` (abstract type members defined as `source`'s) and casts an argument
    * that does not conform to the parameter type the forwarded call expects - as a derivation passing erased arguments
    * does. A parameter type mentioning `source`'s type member must not make that cast name a type that the call
    * rejects.
    */
  private def forwardCastingArguments[A: Type](source: Expr[A]): Expr[A] =
    AnonymousInstance.parse[A] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? =
              cm.method
                .fold(
                  onInstance = _ => source.as_??,
                  onTypes = at => at.typeParams.flatten.zip(ctx.typeParameters).toMap,
                  onValues = av => {
                    val byName = av.totalParameters.flatten.map(_._1).zip(ctx.parameters).toMap
                    byName ++ av.parameters.flatten.map { case (name, param) =>
                      val argument = byName(name)
                      val expected = param.tpe
                      name -> (
                        if (argument.Underlying <:< expected.Underlying) argument
                        else {
                          import expected.Underlying as Expected
                          import argument.Underlying as Argument
                          Expr
                            .quote(Expr.splice(argument.value.asInstanceOf[Expr[Argument]]).asInstanceOf[Expected])
                            .as_??
                        }
                      )
                    }
                  }
                )
                .fold(error => Environment.reportErrorAndAbort(s"${cm.method.name}: $error"), identity)
          }
        }.toMap
        val typeMembers = ai.abstractTypeMembers
          .filterNot(_.isFixed)
          .map { member =>
            member.name -> AnonymousInstance.TypeMemberDefinition.SameAsIn(source.as_??)
          }
          .toMap
        ai.construct(None, Map.empty, overrides, typeMembers) match {
          case Right(constructed) => constructed
          case Left(errors)       => Environment.reportErrorAndAbort(errors.toVector.mkString("; "))
        }
      case ClassViewResult.Incompatible(reason) => Environment.reportErrorAndAbort(reason)
    }

  private val typeClassMemberAndOrderingTypeAI
      : Type[examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering[Option]] =
    Type.of[examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering[Option]]

  /** The cats-tagless pattern: [[forwardCastingArguments]] to a lambda parameter of the enclosing quote. */
  def testAnonymousInstanceForwardCastingInQuote: Expr[
    examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering[
      Option
    ] => examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering[Option]
  ] = {
    implicit val AlgType: Type[examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering[Option]] =
      typeClassMemberAndOrderingTypeAI
    Expr.quote { (source: examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering[Option]) =>
      val _ = source
      Expr.splice(forwardCastingArguments(Expr.quote(source)))
    }
  }

  def testAnonymousInstanceForwardTo[A: Type](source: Expr[A]): Expr[A] = forwardTo(source)((_, _) => ())

  /** [[testAnonymousInstanceForwardTo]] reporting, for each forwarded method, the types the override sees
    * ([[OverrideContext.parameters]] referred to by later types and [[OverrideContext.returnType]]) and the types
    * [[Method.fold]] expects of the forwarded arguments and gives the call.
    */
  def testAnonymousInstanceForwardedTypes[A: Type](source: Expr[A]): Expr[Data] = {
    implicit val DataType: Type[Data] = Type.of[Data]
    val reported = List.newBuilder[(String, Data)]
    val forwarder = forwardTo(source)((methodName, types) => reported += methodName -> types)
    val reportedData = Expr(Data.map(reported.result().sortBy(_._1)*))
    Expr.quote {
      val _ = Expr.splice(forwarder)
      Expr.splice(reportedData)
    }
  }

  private def forwardTo[A: Type](source: Expr[A])(report: (String, Data) => Unit): Expr[A] =
    AnonymousInstance.parse[A] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? = {
              val expected = List.newBuilder[(String, Data)]
              val forwarded = cm.method
                .fold(
                  onInstance = _ => source.as_??,
                  onTypes = at => at.typeParams.flatten.zip(ctx.typeParameters).toMap,
                  onValues = av => {
                    val byName = av.totalParameters.flatten.map(_._1).zip(ctx.parameters).toMap
                    av.parameters.flatten.foreach { case (name, param) =>
                      val argument = byName(name)
                      // An override's own type parameter (`a: A`) prints with its owner on Scala 3.
                      if (!ctx.typeParameters.exists(_.Underlying =:= param.tpe.Underlying))
                        expected += name -> Data(param.tpe.plainPrint)
                      if (!(argument.Underlying <:< param.tpe.Underlying))
                        Environment.reportErrorAndAbort(
                          s"${cm.method.name}: `$name` expects ${param.tpe.plainPrint}, " +
                            s"got ${argument.Underlying.plainPrint}"
                        )
                    }
                    byName
                  }
                )
                .fold(error => Environment.reportErrorAndAbort(s"${cm.method.name}: $error"), identity)
              report(
                cm.method.name,
                Data.map(
                  "first parameter" -> Data(ctx.parameters.headOption.fold("<none>")(_.Underlying.plainPrint)),
                  "returnType" -> Data(ctx.returnType.plainPrint),
                  "forwarded arguments expect" -> Data.map(expected.result()*),
                  "forwarded call returns" -> Data(forwarded.Underlying.plainPrint)
                )
              )
              forwarded
            }
          }
        }.toMap
        ai.construct(None, Map.empty, overrides) match {
          case Right(constructed) => constructed
          case Left(errors)       => Environment.reportErrorAndAbort(errors.toVector.mkString("; "))
        }
      case ClassViewResult.Incompatible(reason) => Environment.reportErrorAndAbort(reason)
    }

  private val unitTypeAI: Type[Unit] = Type.of[Unit]

  /** The getter returns a constant and the setter does nothing, so reading after writing shows both were overridden. */
  def testAnonymousInstanceConstructVar: Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val UnitType: Type[Unit] = unitTypeAI
    implicit val HasVarType: Type[examples.classesedge.AITraitWithVar] =
      Type.of[examples.classesedge.AITraitWithVar]

    AnonymousInstance.parse[examples.classesedge.AITraitWithVar] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? =
              if (ctx.parameters.isEmpty) Expr("the-var").as_??
              else Expr.quote(()).as_??
          }
        }.toMap
        ai.construct(None, Map.empty, overrides) match {
          case Right(constructed) =>
            Expr.quote {
              val inst = Expr.splice(constructed)
              inst.abstractVar = "ignored"
              inst.abstractVar
            }
          case Left(errors) => Expr(s"errors: ${errors.toVector.mkString("; ")}")
        }
      case ClassViewResult.Incompatible(reason) => Expr(s"incompatible: $reason")
    }
  }

  def testAnonymousInstanceTypeMembers[A: Type]: Expr[Data] = Expr {
    AnonymousInstance.parse[A] match {
      case ClassViewResult.Compatible(ai) =>
        Data.map(
          "parents" -> Data((ai.classParent.map(_._1).toList ++ ai.traitParents).map(_.plainPrint).mkString(", ")),
          "mustOverride" -> Data(ai.mustOverride.map(_.method.name).mkString(", ")),
          "abstractTypeMembers" -> Data(ai.abstractTypeMembers.map { member =>
            Data.map(
              "name" -> Data(member.name),
              "declaredIn" -> Data(member.declaredIn.plainPrint),
              "isFixed" -> Data(member.isFixed),
              "isTypeConstructor" -> Data(member.isTypeConstructor)
            )
          })
        )
      case ClassViewResult.Incompatible(reason) => Data.map("incompatible" -> Data(reason))
    }
  }

  /** Builds the instance with every abstract method implemented by `body` (given the override's context).
    *
    * A body's own type mentions the type member through another path (`Option[String]`, `Option[source.T]`) than the
    * override's result type (`Option[this.T]`), so it is only labelled with the latter.
    */
  private def constructTypeMemberAlgebra[A: Type](
      typeMemberDefinitions: Map[String, AnonymousInstance.TypeMemberDefinition]
  )(body: OverrideContext => Expr[Any]): Either[String, Expr[A]] =
    AnonymousInstance.parse[A] match {
      case ClassViewResult.Compatible(ai) =>
        val overrides: Map[UntypedMethod, OverrideBody] = ai.mustOverride.map { cm =>
          cm.method.asUntyped -> new OverrideBody {
            def apply(ctx: OverrideContext): Expr_?? = {
              import ctx.returnType.Underlying as R
              body(ctx).asInstanceOf[Expr[R]].as_??
            }
          }
        }.toMap
        ai.construct(None, Map.empty, overrides, typeMemberDefinitions).left.map { errors =>
          s"errors: ${errors.toVector.mkString("; ")}"
        }
      case ClassViewResult.Incompatible(reason) => Left(s"incompatible: $reason")
    }

  private def intParameter(ctx: OverrideContext): Expr[Int] = ctx.parameters.head.value.asInstanceOf[Expr[Int]]

  private val auxOfStringTypeAI: Type[examples.anonymous_instances.AlgWithTypeMember.Aux[Option, String]] =
    Type.of[examples.anonymous_instances.AlgWithTypeMember.Aux[Option, String]]
  private val inlineRefinementTypeAI: Type[examples.anonymous_instances.AlgWithTypeMember[Option] { type T = String }] =
    Type.of[examples.anonymous_instances.AlgWithTypeMember[Option] { type T = String }]

  /** The refinement's `type T = String` is what makes `a` return `Option[String]` at the call site. */
  def testAnonymousInstanceRefinedTypeMemberThroughAlias: Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val AuxType: Type[examples.anonymous_instances.AlgWithTypeMember.Aux[Option, String]] = auxOfStringTypeAI
    constructTypeMemberAlgebra[examples.anonymous_instances.AlgWithTypeMember.Aux[Option, String]](Map.empty) { ctx =>
      Expr.quote(Option(Expr.splice(intParameter(ctx)).toString))
    } match {
      case Right(constructed) =>
        Expr.quote {
          val result: Option[String] = Expr.splice(constructed).a(42)
          result.toString
        }
      case Left(errors) => Expr(errors)
    }
  }

  def testAnonymousInstanceRefinedTypeMemberInline: Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val RefinedType: Type[examples.anonymous_instances.AlgWithTypeMember[Option] { type T = String }] =
      inlineRefinementTypeAI
    constructTypeMemberAlgebra[examples.anonymous_instances.AlgWithTypeMember[Option] { type T = String }](
      Map.empty
    ) { ctx =>
      Expr.quote(Option(Expr.splice(intParameter(ctx)).toString + "!"))
    }.fold(
      errors => Expr(errors),
      constructed =>
        Expr.quote {
          val result: Option[String] = Expr.splice(constructed).a(42)
          result.toString
        }
    )
  }

  private val boundAuxTypeAI: Type[
    examples.anonymous_instances.AlgWithTypeBound.Aux[List, examples.anonymous_instances.AlgWithTypeBound.Circle.type]
  ] =
    Type.of[
      examples.anonymous_instances.AlgWithTypeBound.Aux[List, examples.anonymous_instances.AlgWithTypeBound.Circle.type]
    ]
  private val boundTypeAI: Type[examples.anonymous_instances.AlgWithTypeBound[List]] =
    Type.of[examples.anonymous_instances.AlgWithTypeBound[List]]
  private val squareTypeAI: Type[examples.anonymous_instances.AlgWithTypeBound.Square.type] =
    Type.of[examples.anonymous_instances.AlgWithTypeBound.Square.type]

  /** A bounded member fixed by a refinement, and a bounded member defined with an alias by the caller. */
  def testAnonymousInstanceBoundedTypeMember: Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val BoundAuxType: Type[
      examples.anonymous_instances.AlgWithTypeBound.Aux[List, examples.anonymous_instances.AlgWithTypeBound.Circle.type]
    ] =
      boundAuxTypeAI
    implicit val BoundType: Type[examples.anonymous_instances.AlgWithTypeBound[List]] = boundTypeAI
    val fixed = constructTypeMemberAlgebra[
      examples.anonymous_instances.AlgWithTypeBound.Aux[List, examples.anonymous_instances.AlgWithTypeBound.Circle.type]
    ](Map.empty) { _ =>
      Expr.quote(List(examples.anonymous_instances.AlgWithTypeBound.Circle))
    }
    val defined = constructTypeMemberAlgebra[examples.anonymous_instances.AlgWithTypeBound[List]](
      Map("T" -> AnonymousInstance.TypeMemberDefinition.Alias(squareTypeAI.as_??))
    ) { _ =>
      Expr.quote(List(examples.anonymous_instances.AlgWithTypeBound.Square))
    }
    (fixed, defined) match {
      case (Right(fixedInstance), Right(definedInstance)) =>
        Expr.quote {
          val circles: List[examples.anonymous_instances.AlgWithTypeBound.Circle.type] = Expr.splice(fixedInstance).t
          circles.toString + "|" + Expr.splice(definedInstance).t.toString
        }
      case (fixedResult, definedResult) =>
        Expr(fixedResult.left.getOrElse("fixed: success") + "|" + definedResult.left.getOrElse("defined: success"))
    }
  }

  private val typeClassAuxTypeAI: Type[examples.anonymous_instances.AlgWithAbstractTypeClass.Aux[Option, Ordering]] =
    Type.of[examples.anonymous_instances.AlgWithAbstractTypeClass.Aux[Option, Ordering]]

  /** `type TC[T] = Ordering[T]` lets the call site summon `inst.TC[Int]` as an `Ordering[Int]`. */
  def testAnonymousInstanceRefinedTypeConstructorMember: Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val TypeClassAuxType: Type[examples.anonymous_instances.AlgWithAbstractTypeClass.Aux[Option, Ordering]] =
      typeClassAuxTypeAI
    constructTypeMemberAlgebra[examples.anonymous_instances.AlgWithAbstractTypeClass.Aux[Option, Ordering]](
      Map.empty
    ) { ctx =>
      val value = ctx.parameters.head.value.asInstanceOf[Expr[Any]]
      Expr.quote(Option(Expr.splice(value).toString))
    } match {
      case Right(constructed) =>
        Expr.quote {
          Expr.splice(constructed).a(3).toString
        }
      case Left(errors) => Expr(errors)
    }
  }

  private val typeMemberOfListTypeAI: Type[examples.anonymous_instances.AlgWithTypeMember[List]] =
    Type.of[examples.anonymous_instances.AlgWithTypeMember[List]]
  private val typeMemberOfOptionTypeAI: Type[examples.anonymous_instances.AlgWithTypeMember[Option]] =
    Type.of[examples.anonymous_instances.AlgWithTypeMember[Option]]

  /** The cats-tagless pattern: the new instance wraps `source`, so its `type T = source.T`. */
  def testAnonymousInstanceTypeMemberFromSource
      : Expr[examples.anonymous_instances.AlgWithTypeMember[List] => String] = {
    implicit val ListAlgType: Type[examples.anonymous_instances.AlgWithTypeMember[List]] = typeMemberOfListTypeAI
    Expr.quote { (source: examples.anonymous_instances.AlgWithTypeMember[List]) =>
      val _ = source
      Expr.splice(wrapTypeMemberSource(Expr.quote(source)))
    }
  }

  private def wrapTypeMemberSource(source: Expr[examples.anonymous_instances.AlgWithTypeMember[List]]): Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val ListAlgType: Type[examples.anonymous_instances.AlgWithTypeMember[List]] = typeMemberOfListTypeAI
    implicit val OptionAlgType: Type[examples.anonymous_instances.AlgWithTypeMember[Option]] = typeMemberOfOptionTypeAI
    constructTypeMemberAlgebra[examples.anonymous_instances.AlgWithTypeMember[Option]](
      Map("T" -> AnonymousInstance.TypeMemberDefinition.SameAsIn(source.as_??))
    ) { ctx =>
      Expr.quote(Expr.splice(source).a(Expr.splice(intParameter(ctx))).headOption)
    } match {
      case Right(constructed) =>
        Expr.quote {
          Expr.splice(constructed).a(2).toString
        }
      case Left(errors) => Expr(errors)
    }
  }

  private val typeClassOfListTypeAI: Type[examples.anonymous_instances.AlgWithAbstractTypeClass[List]] =
    Type.of[examples.anonymous_instances.AlgWithAbstractTypeClass[List]]
  private val typeClassOfOptionTypeAI: Type[examples.anonymous_instances.AlgWithAbstractTypeClass[Option]] =
    Type.of[examples.anonymous_instances.AlgWithAbstractTypeClass[Option]]

  /** `type TC[T] = source.TC[T]`: a member with type parameters is defined through the wrapped instance too. */
  def testAnonymousInstanceTypeConstructorMemberFromSource
      : Expr[examples.anonymous_instances.AlgWithAbstractTypeClass[List] => String] = {
    implicit val ListAlgType: Type[examples.anonymous_instances.AlgWithAbstractTypeClass[List]] = typeClassOfListTypeAI
    Expr.quote { (source: examples.anonymous_instances.AlgWithAbstractTypeClass[List]) =>
      val _ = source
      Expr.splice(wrapTypeConstructorMemberSource(Expr.quote(source)))
    }
  }

  private def wrapTypeConstructorMemberSource(
      source: Expr[examples.anonymous_instances.AlgWithAbstractTypeClass[List]]
  ): Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val ListAlgType: Type[examples.anonymous_instances.AlgWithAbstractTypeClass[List]] = typeClassOfListTypeAI
    implicit val OptionAlgType: Type[examples.anonymous_instances.AlgWithAbstractTypeClass[Option]] =
      typeClassOfOptionTypeAI
    constructTypeMemberAlgebra[examples.anonymous_instances.AlgWithAbstractTypeClass[Option]](
      Map("TC" -> AnonymousInstance.TypeMemberDefinition.SameAsIn(source.as_??))
    ) { ctx =>
      val value = ctx.parameters.head.value.asInstanceOf[Expr[Any]]
      Expr.quote(Option(Expr.splice(value).toString))
    } match {
      case Right(constructed) =>
        Expr.quote {
          val instance = Expr.splice(constructed)
          if (instance ne null) "constructed" else "null"
        }
      case Left(errors) => Expr(errors)
    }
  }

  /** The value parameters of every method that has to be overridden, as `totalParameters` lists them. */
  def testAnonymousInstanceOverriddenParameters[A: Type]: Expr[Data] = Expr {
    AnonymousInstance.parse[A] match {
      case ClassViewResult.Compatible(ai) =>
        Data.map(ai.mustOverride.map { cm =>
          // Context-bound evidence is named by the compiler, differently across versions.
          def paramName(name: String): String = if (name.startsWith("evidence$")) "evidence" else name
          cm.method.name -> Data(cm.method.totalParameters.map(_.keys.map(paramName).mkString("(", ", ", ")")).mkString)
        }*)
      case ClassViewResult.Incompatible(reason) => Data.map("incompatible" -> Data(reason))
    }
  }

  private val erasedTypeMemberTypeAI: Type[examples.anonymous_instances.AlgWithTypeMember[
    examples.anonymous_instances.ErasedWitness.W
  ]] = Type.of[examples.anonymous_instances.AlgWithTypeMember[examples.anonymous_instances.ErasedWitness.W]]
  private val erasedAuxTypeAI: Type[examples.anonymous_instances.AlgWithTypeMember.Aux[
    examples.anonymous_instances.ErasedWitness.W,
    String
  ]] =
    Type.of[examples.anonymous_instances.AlgWithTypeMember.Aux[examples.anonymous_instances.ErasedWitness.W, String]]

  /** `F[T]` with an alias type constructor (`W[A] = Any`): the override's result is `W[this.T]`, not `Any[this.T]`. */
  def testAnonymousInstanceAliasTypeConstructor
      : Expr[examples.anonymous_instances.AlgWithTypeMember[examples.anonymous_instances.ErasedWitness.W] => String] = {
    implicit val ErasedAlgType
        : Type[examples.anonymous_instances.AlgWithTypeMember[examples.anonymous_instances.ErasedWitness.W]] =
      erasedTypeMemberTypeAI
    Expr.quote {
      (source: examples.anonymous_instances.AlgWithTypeMember[examples.anonymous_instances.ErasedWitness.W]) =>
        val _ = source
        Expr.splice(wrapAliasTypeConstructorSource(Expr.quote(source)))
    }
  }

  private def wrapAliasTypeConstructorSource(
      source: Expr[examples.anonymous_instances.AlgWithTypeMember[examples.anonymous_instances.ErasedWitness.W]]
  ): Expr[String] = {
    implicit val StringType: Type[String] = stringTypeAI
    implicit val ErasedAlgType
        : Type[examples.anonymous_instances.AlgWithTypeMember[examples.anonymous_instances.ErasedWitness.W]] =
      erasedTypeMemberTypeAI
    implicit val ErasedAuxType: Type[examples.anonymous_instances.AlgWithTypeMember.Aux[
      examples.anonymous_instances.ErasedWitness.W,
      String
    ]] = erasedAuxTypeAI
    val wrapped = constructTypeMemberAlgebra[
      examples.anonymous_instances.AlgWithTypeMember[examples.anonymous_instances.ErasedWitness.W]
    ](Map("T" -> AnonymousInstance.TypeMemberDefinition.SameAsIn(source.as_??))) { ctx =>
      Expr.quote(Expr.splice(source).a(Expr.splice(intParameter(ctx))))
    }
    val refined = constructTypeMemberAlgebra[
      examples.anonymous_instances.AlgWithTypeMember.Aux[examples.anonymous_instances.ErasedWitness.W, String]
    ](Map.empty) { ctx =>
      Expr.quote("b" * Expr.splice(intParameter(ctx)))
    }
    (wrapped, refined) match {
      case (Right(wrappedInstance), Right(refinedInstance)) =>
        Expr.quote {
          Expr.splice(wrappedInstance).a(2).toString + "|" + Expr.splice(refinedInstance).a(3).toString
        }
      case (wrappedResult, refinedResult) =>
        Expr(wrappedResult.left.getOrElse("wrapped: success") + "|" + refinedResult.left.getOrElse("refined: success"))
    }
  }
}

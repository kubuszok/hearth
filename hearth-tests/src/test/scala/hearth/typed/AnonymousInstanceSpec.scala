package hearth
package typed

import hearth.data.Data

final class AnonymousInstanceSpec extends MacroSuite {

  group("typed.Classes") {

    group("AnonymousInstance") {

      group("parse: validation rejects invalid types") {
        import AnonymousInstanceFixtures.testAnonymousInstanceParse

        test("rejects final class") {
          testAnonymousInstanceParse[examples.anonymous_instances.FinalClass] <==> Data.map(
            "result" -> Data("incompatible"),
            "reason" -> Data(
              "Cannot create anonymous instance of final type hearth.examples.anonymous_instances.FinalClass"
            )
          )
        }

        test("rejects sealed trait") {
          testAnonymousInstanceParse[examples.anonymous_instances.SealedTrait] <==> Data.map(
            "result" -> Data("incompatible"),
            "reason" -> Data(
              "Cannot create anonymous instance of sealed type hearth.examples.anonymous_instances.SealedTrait"
            )
          )
        }

        test("rejects class with private constructor") {
          testAnonymousInstanceParse[examples.anonymous_instances.PrivateConstructor] <==> Data.map(
            "result" -> Data("incompatible"),
            "reason" -> Data(
              "No accessible constructor for hearth.examples.anonymous_instances.PrivateConstructor: " +
                "new hearth.examples.anonymous_instances.PrivateConstructor(x: scala.Int)"
            )
          )
        }

        test("rejects type not accessible at the call site") {
          AnonymousInstanceFixtures.testAnonymousInstanceParseInaccessible <==> Data.map(
            "result" -> Data("incompatible"),
            "reason" -> Data(
              "Type hearth.examples.anonymous_instances.PackagePrivateTrait is not accessible at the call site"
            )
          )
        }

        test("rejects more than one class parent") {
          AnonymousInstanceFixtures.testAnonymousInstanceParseWithMixins[
            examples.anonymous_instances.AbstractClassNoArgs,
            examples.anonymous_instances.AbstractClassWithArgs
          ] <==> Data.map(
            "result" -> Data("incompatible"),
            "reason" -> Data(
              "At most one class parent allowed, got: hearth.examples.anonymous_instances.AbstractClassNoArgs, " +
                "hearth.examples.anonymous_instances.AbstractClassWithArgs"
            )
          )
        }
      }

      group("parse: method classification for single parent") {
        import AnonymousInstanceFixtures.testAnonymousInstanceParse

        test("simple trait — all methods abstract") {
          testAnonymousInstanceParse[examples.anonymous_instances.SimpleTrait] <==> Data.map(
            "result" -> Data("compatible"),
            "classParent" -> Data("<none>"),
            "traitParents" -> Data("hearth.examples.anonymous_instances.SimpleTrait"),
            "mustOverride" -> Data("value"),
            "mayOverride" -> Data(""),
            "cannotOverride" -> Data(""),
            "diamondConflicts" -> Data("")
          )
        }

        test("trait with vararg abstract method") {
          testAnonymousInstanceParse[examples.anonymous_instances.TraitWithVarargMethod] <==> Data.map(
            "result" -> Data("compatible"),
            "classParent" -> Data("<none>"),
            "traitParents" -> Data("hearth.examples.anonymous_instances.TraitWithVarargMethod"),
            "mustOverride" -> Data("sum"),
            "mayOverride" -> Data(""),
            "cannotOverride" -> Data(""),
            "diamondConflicts" -> Data("")
          )
        }

        test("trait with concrete and abstract methods") {
          testAnonymousInstanceParse[examples.anonymous_instances.TraitWithConcreteMethod] <==> Data.map(
            "result" -> Data("compatible"),
            "classParent" -> Data("<none>"),
            "traitParents" -> Data("hearth.examples.anonymous_instances.TraitWithConcreteMethod"),
            "mustOverride" -> Data("abstractMethod"),
            "mayOverride" -> Data("concreteMethod"),
            "cannotOverride" -> Data(""),
            "diamondConflicts" -> Data("")
          )
        }

        test("trait with final method — classified as CannotOverride") {
          testAnonymousInstanceParse[examples.anonymous_instances.TraitWithFinalMethod] <==> Data.map(
            "result" -> Data("compatible"),
            "classParent" -> Data("<none>"),
            "traitParents" -> Data("hearth.examples.anonymous_instances.TraitWithFinalMethod"),
            "mustOverride" -> Data("abstractMethod"),
            "mayOverride" -> Data(""),
            "cannotOverride" -> Data("finalMethod"),
            "diamondConflicts" -> Data("")
          )
        }

        test("trait with val, var, and def") {
          testAnonymousInstanceParse[examples.anonymous_instances.TraitWithValAndVar] <==> Data.map(
            "result" -> Data("compatible"),
            "classParent" -> Data("<none>"),
            "traitParents" -> Data("hearth.examples.anonymous_instances.TraitWithValAndVar"),
            "mustOverride" -> Data("abstractDef, abstractVal, abstractVar, abstractVar_="),
            "mayOverride" -> Data(""),
            "cannotOverride" -> Data(""),
            "diamondConflicts" -> Data("")
          )
        }

        test("abstract class without args") {
          testAnonymousInstanceParse[examples.anonymous_instances.AbstractClassNoArgs] <==> Data.map(
            "result" -> Data("compatible"),
            "classParent" -> Data("hearth.examples.anonymous_instances.AbstractClassNoArgs"),
            "traitParents" -> Data(""),
            "mustOverride" -> Data("abstractMethod"),
            "mayOverride" -> Data("concreteMethod"),
            "cannotOverride" -> Data(""),
            "diamondConflicts" -> Data("")
          )
        }

        test("abstract class with constructor args") {
          testAnonymousInstanceParse[examples.anonymous_instances.AbstractClassWithArgs] <==> Data.map(
            "result" -> Data("compatible"),
            "classParent" -> Data("hearth.examples.anonymous_instances.AbstractClassWithArgs"),
            "traitParents" -> Data(""),
            "mustOverride" -> Data("abstractMethod"),
            "mayOverride" -> Data("x, y"),
            "cannotOverride" -> Data(""),
            "diamondConflicts" -> Data("")
          )
        }

        test("generic parent with applied type parameters") {
          testAnonymousInstanceParse[examples.anonymous_instances.GenericParent[Int]] <==> Data.map(
            "result" -> Data("compatible"),
            "classParent" -> Data("<none>"),
            "traitParents" -> Data("hearth.examples.anonymous_instances.GenericParent[scala.Int]"),
            "mustOverride" -> Data("transform, value"),
            "mayOverride" -> Data(""),
            "cannotOverride" -> Data(""),
            "diamondConflicts" -> Data("")
          )
        }

        test("abstract class with multiple constructors") {
          testAnonymousInstanceParse[examples.anonymous_instances.AbstractClassMultipleCtors] <==> Data.map(
            "result" -> Data("compatible"),
            "classParent" -> Data("hearth.examples.anonymous_instances.AbstractClassMultipleCtors"),
            "traitParents" -> Data(""),
            "mustOverride" -> Data("abstractMethod"),
            "mayOverride" -> Data("x"),
            "cannotOverride" -> Data(""),
            "diamondConflicts" -> Data("")
          )
        }

        test("trait with overloaded abstract methods — each overload is MustOverride") {
          testAnonymousInstanceParse[examples.anonymous_instances.TraitWithOverloads] <==> Data.map(
            "result" -> Data("compatible"),
            "classParent" -> Data("<none>"),
            "traitParents" -> Data("hearth.examples.anonymous_instances.TraitWithOverloads"),
            "mustOverride" -> Data("overloaded, overloaded, overloaded"),
            "mayOverride" -> Data(""),
            "cannotOverride" -> Data(""),
            "diamondConflicts" -> Data("")
          )
        }

        test("trait with generic abstract method — MustOverride") {
          testAnonymousInstanceParse[examples.anonymous_instances.TraitWithGenericMethod] <==> Data.map(
            "result" -> Data("compatible"),
            "classParent" -> Data("<none>"),
            "traitParents" -> Data("hearth.examples.anonymous_instances.TraitWithGenericMethod"),
            "mustOverride" -> Data("identity"),
            "mayOverride" -> Data(""),
            "cannotOverride" -> Data(""),
            "diamondConflicts" -> Data("")
          )
        }

        test("trait with bounded generic abstract method — MustOverride") {
          testAnonymousInstanceParse[examples.anonymous_instances.TraitWithBoundedGenericMethod] <==> Data.map(
            "result" -> Data("compatible"),
            "classParent" -> Data("<none>"),
            "traitParents" -> Data("hearth.examples.anonymous_instances.TraitWithBoundedGenericMethod"),
            "mustOverride" -> Data("firstOf"),
            "mayOverride" -> Data(""),
            "cannotOverride" -> Data(""),
            "diamondConflicts" -> Data("")
          )
        }
      }

      group("parse: multiple parents") {
        import AnonymousInstanceFixtures.testAnonymousInstanceParseWithMixins

        test("class parent with trait mixin") {
          testAnonymousInstanceParseWithMixins[
            examples.anonymous_instances.AbstractClassNoArgs,
            examples.anonymous_instances.MixinA
          ] <==> Data.map(
            "result" -> Data("compatible"),
            "classParent" -> Data("hearth.examples.anonymous_instances.AbstractClassNoArgs"),
            "traitParents" -> Data("hearth.examples.anonymous_instances.MixinA"),
            "mustOverride" -> Data("abstractMethod, fromA"),
            "mayOverride" -> Data("concreteMethod"),
            "cannotOverride" -> Data(""),
            "diamondConflicts" -> Data(""),
            "constructorCount" -> Data(1)
          )
        }

        test("trait parent with trait mixin") {
          testAnonymousInstanceParseWithMixins[
            examples.anonymous_instances.MixinA,
            examples.anonymous_instances.MixinB
          ] <==> Data.map(
            "result" -> Data("compatible"),
            "classParent" -> Data("<none>"),
            "traitParents" -> Data(
              "hearth.examples.anonymous_instances.MixinA, hearth.examples.anonymous_instances.MixinB"
            ),
            "mustOverride" -> Data("fromA, fromB"),
            "mayOverride" -> Data(""),
            "cannotOverride" -> Data(""),
            "diamondConflicts" -> Data(""),
            "constructorCount" -> Data(0)
          )
        }

        test("diamond conflict — two traits implementing same method") {
          testAnonymousInstanceParseWithMixins[
            examples.anonymous_instances.DiamondLeft,
            examples.anonymous_instances.DiamondRight
          ] <==> Data.map(
            "result" -> Data("compatible"),
            "classParent" -> Data("<none>"),
            "traitParents" -> Data(
              "hearth.examples.anonymous_instances.DiamondLeft, hearth.examples.anonymous_instances.DiamondRight"
            ),
            "mustOverride" -> Data(""),
            "mayOverride" -> Data(""),
            "cannotOverride" -> Data(""),
            "diamondConflicts" -> Data("method"),
            "constructorCount" -> Data(0)
          )
        }

        test("abstract class with multiple constructors — reports constructor count") {
          testAnonymousInstanceParseWithMixins[
            examples.anonymous_instances.AbstractClassMultipleCtors,
            examples.anonymous_instances.MixinA
          ] <==> Data.map(
            "result" -> Data("compatible"),
            "classParent" -> Data("hearth.examples.anonymous_instances.AbstractClassMultipleCtors"),
            "traitParents" -> Data("hearth.examples.anonymous_instances.MixinA"),
            "mustOverride" -> Data("abstractMethod, fromA"),
            "mayOverride" -> Data("x"),
            "cannotOverride" -> Data(""),
            "diamondConflicts" -> Data(""),
            "constructorCount" -> Data(2)
          )
        }
      }

      group("construct: building anonymous instances") {
        import AnonymousInstanceFixtures.{testAnonymousInstanceConstruct, testAnonymousInstanceConstructWithMixins}

        test("simple trait") {
          testAnonymousInstanceConstruct[examples.anonymous_instances.SimpleTrait] <==> "success"
        }

        test("trait with concrete method") {
          testAnonymousInstanceConstruct[examples.anonymous_instances.TraitWithConcreteMethod] <==> "success"
        }

        test("trait with methods using an inner type of the trait") {
          testAnonymousInstanceConstruct[examples.anonymous_instances.TraitWithEmbedded] <==> "success"
        }

        test("an alias applied to a witness constructor is constructed through the class it stands for") {
          import examples.anonymous_instances.AlgebraWithExtra
          AnonymousInstanceFixtures.testAnonymousInstanceConstructNamingReturnTypes[
            AlgebraWithExtra.FixedString[AlgebraWithExtra.Witness]
          ] <==> "success"
        }

        test("trait with methods using an inner type of the trait, with bodies naming the return type") {
          AnonymousInstanceFixtures.testAnonymousInstanceConstructNamingReturnTypes[
            examples.anonymous_instances.TraitWithEmbedded
          ] <==> "success"
        }

        test("abstract class without args") {
          testAnonymousInstanceConstruct[examples.anonymous_instances.AbstractClassNoArgs] <==> "success"
        }

        test("abstract class with constructor args") {
          testAnonymousInstanceConstruct[examples.anonymous_instances.AbstractClassWithArgs] <==> "success"
        }

        test("generic parent with applied type parameters") {
          testAnonymousInstanceConstruct[examples.anonymous_instances.GenericParent[Int]] <==> "success"
        }

        test("generic abstract class with constructor args through type aliases") {
          testAnonymousInstanceConstruct[examples.anonymous_instances.GenericAbstractClassWithArgs.Partial[Int]] <==>
            "success"
          testAnonymousInstanceConstruct[
            examples.anonymous_instances.GenericAbstractClassWithArgs.Reordered[Int, Any]
          ] <==>
            "success"
          testAnonymousInstanceConstruct[
            examples.anonymous_instances.GenericAbstractClassWithArgs.ReorderedPartial[Int]
          ] <==> "success"
        }

        test("abstract class with default constructor args") {
          testAnonymousInstanceConstruct[examples.anonymous_instances.AbstractClassWithDefaults] <==> "success"
        }

        test("trait with vararg abstract method") {
          testAnonymousInstanceConstruct[examples.anonymous_instances.TraitWithVarargMethod] <==> "success"
        }

        test("trait with overloaded abstract methods (default override bodies)") {
          testAnonymousInstanceConstruct[examples.anonymous_instances.TraitWithOverloads] <==> "success"
        }

        test("each overloaded override is generated distinctly and resolved at runtime") {
          // overloaded(Int): String -> "int->string"; overloaded(String): Int -> 1; overloaded(Int, Int): Int -> 2
          AnonymousInstanceFixtures.testAnonymousInstanceConstructOverloads <==> "int->string|1|2"
        }

        test("generic override body is polymorphic and applied at distinct instantiations") {
          // identity[T](t) returns its argument, exercised at T = String and T = Int
          AnonymousInstanceFixtures.testAnonymousInstanceConstructGeneric <==> "hello|42"
        }

        test("generic method with concrete return sees returnType=String (not Any)") {
          // describe[T](x): String — override returns a String, requires ctx.returnType to be the concrete String
          AnonymousInstanceFixtures.testAnonymousInstanceConstructGenericConcreteReturn <==> "described|described"
        }

        test("generic method with no value params can name its type parameter via ctx.typeParameters") {
          // emptyList[T]: List[T] — override builds List.empty[T] using ctx.typeParameters.head
          AnonymousInstanceFixtures.testAnonymousInstanceConstructGenericFactory <==> "[]|0"
        }

        test("symbolic/operator method name is synthesized and resolved") {
          // +(x: Int): Int — override returns its argument
          AnonymousInstanceFixtures.testAnonymousInstanceConstructSymbolic <==> "41"
        }

        test("method with a trailing implicit parameter clause keeps the implicit modifier") {
          // run(cmd)(implicit cfg): String — override joins both, invoked with implicit cfg = 7
          AnonymousInstanceFixtures.testAnonymousInstanceConstructImplicitParam <==> "go7"
        }

        test("abstract val is overridden with a val member") {
          // val abstractVal: String — override emits a val
          AnonymousInstanceFixtures.testAnonymousInstanceConstructAbstractVal <==> "the-val"
        }

        test("this.type return resolves to the synthesized subtype, gated via OverrideContext.returnsThisType") {
          // chain: this.type returns `this` (returnsThisType=true); sibling: Int returns 7 (returnsThisType=false) —
          // proves the flag distinguishes them and `this` conforms to the override's this.type
          AnonymousInstanceFixtures.testAnonymousInstanceConstructThisType <==> "true|7"
        }

        test("methods with dependent types can be forwarded to another instance with Method.fold") {
          import examples.anonymous_instances.{AlgebraWithDependentTypes, DepFn}
          val forwarder =
            AnonymousInstanceFixtures.testAnonymousInstanceForwardTo[AlgebraWithDependentTypes](
              AlgebraWithDependentTypes.impl
            )
          forwarder.dependent(DepFn.intToString)("out").map(_(1)).mkString(", ") <==> "out, int:1"
          forwarder.dependentResult(DepFn.intToString)(2) <==> "int:2"
        }

        test("forwarded methods with dependent types see the types mentioning the override's parameters") {
          AnonymousInstanceFixtures.testAnonymousInstanceForwardedTypes[
            examples.anonymous_instances.AlgebraWithDependentTypes
          ](examples.anonymous_instances.AlgebraWithDependentTypes.impl) <==> Data.map(
            "dependent" -> Data.map(
              "first parameter" -> Data("f.type"),
              "returnType" -> Data("scala.collection.immutable.List[scala.Function1[A, f.Out]]"),
              "forwarded arguments expect" -> Data.map(
                "f" -> Data("hearth.examples.anonymous_instances.DepFn[A]"),
                "out" -> Data("f.Out")
              ),
              "forwarded call returns" -> Data("scala.collection.immutable.List[scala.Function1[A, f.Out]]")
            ),
            "dependentResult" -> Data.map(
              "first parameter" -> Data("f.type"),
              "returnType" -> Data("f.Out"),
              "forwarded arguments expect" -> Data.map(
                "f" -> Data("hearth.examples.anonymous_instances.DepFn[A]")
              ),
              "forwarded call returns" -> Data("f.Out")
            )
          )
        }

        test("OverrideContext.returnType of a method with a dependent result type mentions the override's parameter") {
          AnonymousInstanceFixtures.testAnonymousInstanceConstructNamingReturnTypes[
            examples.anonymous_instances.AlgebraWithDependentTypes
          ] <==> "success"
        }

        test("class parent with trait mixin") {
          testAnonymousInstanceConstructWithMixins[
            examples.anonymous_instances.AbstractClassNoArgs,
            examples.anonymous_instances.MixinA
          ] <==> "success"
        }

        test("two trait mixins") {
          testAnonymousInstanceConstructWithMixins[
            examples.anonymous_instances.MixinA,
            examples.anonymous_instances.MixinB
          ] <==> "success"
        }

        // Scala 2: a premature c.typecheck of the generated `new` tree breaks anonymous instances in call-site-local
        // scopes.
        test("anonymous instance of a trait defined locally at the call site") {
          trait LocalTrait {
            def value: Int
          }
          testAnonymousInstanceConstruct[LocalTrait] <==> "success"
        }

        // Scala 2: a premature c.typecheck of the generated `new` tree breaks anonymous instances whose override bodies
        // reference call-site-scoped expressions.
        test("override body can splice an expression captured from the call site") {
          val captured = List("captured", "value").mkString("-") // a local val, not a literal
          AnonymousInstanceFixtures.testAnonymousInstanceCapturedOverride(captured) <==> "captured-value!"
        }

        test("override body can reference a lambda parameter of an enclosing Expr.quote (cats-tagless pattern)") {
          AnonymousInstanceFixtures.testAnonymousInstanceOverrideReferencingQuoteParam.apply("quoted") <==> "quoted!"
        }

        // DirectStyle runs the continuation on a DirectStyleExecutor thread, and the instance is constructed INSIDE an
        // Expr.splice - owners/scopes of the created vals must still be consistent under -Xcheck-macros.
        test("anonymous instance with a DirectStyle+createVal body derived inside a splice") {
          AnonymousInstanceFixtures.testAnonymousInstanceValDefBodyInSplice <==> "base-one"
        }

        test("two anonymous instances with DirectStyle+createVal bodies derived in one splice expansion") {
          AnonymousInstanceFixtures.testAnonymousInstanceTwoValDefInstancesInSplice <==> "base-one|base-two"
        }

        test("override body can use the override's own parameters together with captured expressions") {
          val captured = List("ctx").mkString
          AnonymousInstanceFixtures.testAnonymousInstanceOverrideUsingParams(captured) <==> "ctx! echo"
        }

        test("OverrideContext.parameters have the types of the overridden method's parameters") {
          AnonymousInstanceFixtures.testAnonymousInstanceOverrideParameterTypes <==> "<: String: true, Nothing: false"
        }

        test("rejects final class") {
          testAnonymousInstanceConstruct[examples.anonymous_instances.FinalClass] <==>
            "incompatible: Cannot create anonymous instance of final type hearth.examples.anonymous_instances.FinalClass"
        }

        test("rejects sealed trait") {
          testAnonymousInstanceConstruct[examples.anonymous_instances.SealedTrait] <==>
            "incompatible: Cannot create anonymous instance of sealed type hearth.examples.anonymous_instances.SealedTrait"
        }
      }

      group("construct: error reporting") {
        import AnonymousInstanceFixtures.{
          testAnonymousInstanceConstructNoOverrides,
          testAnonymousInstanceConstructNoOverridesWithMixins,
          testAnonymousInstanceConstructOverridingFinal
        }

        test("reports missing required override") {
          testAnonymousInstanceConstructNoOverrides[examples.anonymous_instances.SimpleTrait] <==>
            "errors: Missing required override: value (hearth.examples.anonymous_instances.SimpleTrait: def value: scala.Int)"
        }

        test("aggregates multiple missing required overrides") {
          testAnonymousInstanceConstructNoOverridesWithMixins[
            examples.anonymous_instances.MixinA,
            examples.anonymous_instances.MixinB
          ] <==>
            ("errors: Missing required override: fromA (hearth.examples.anonymous_instances.MixinA: def fromA: java.lang.String); " +
              "Missing required override: fromB (hearth.examples.anonymous_instances.MixinA: def fromB: scala.Int)")
        }

        test("reports overriding a final method") {
          testAnonymousInstanceConstructOverridingFinal[examples.anonymous_instances.TraitWithFinalMethod](
            "finalMethod"
          ) <==>
            "errors: Cannot override final method: finalMethod (hearth.examples.anonymous_instances.TraitWithFinalMethod: final def finalMethod: scala.Int)"
        }

        test("reports unresolved diamond conflict") {
          testAnonymousInstanceConstructNoOverridesWithMixins[
            examples.anonymous_instances.DiamondLeft,
            examples.anonymous_instances.DiamondRight
          ] <==>
            "errors: Diamond conflict for method 'method' — conflicting implementations from: hearth.examples.anonymous_instances.DiamondLeft, hearth.examples.anonymous_instances.DiamondRight"
        }
      }

      group("construct: constructor selection") {
        import AnonymousInstanceFixtures.testAnonymousInstanceConstructWithCtorIndex

        test("selects first constructor (primary) by index 0") {
          testAnonymousInstanceConstructWithCtorIndex[
            examples.anonymous_instances.AbstractClassMultipleCtors
          ](0) <==> "success"
        }

        test("selects second constructor by index 1") {
          testAnonymousInstanceConstructWithCtorIndex[
            examples.anonymous_instances.AbstractClassMultipleCtors
          ](1) <==> "success"
        }
      }

      group("edge cases") {
        import AnonymousInstanceFixtures.{
          testAnonymousInstanceClassifiedMethodsWithMixins,
          testAnonymousInstanceConstruct,
          testAnonymousInstanceConstructNoOverridesWithMixins,
          testAnonymousInstanceConstructWithoutConstructor,
          testAnonymousInstanceParse
        }

        test("rejects class whose constructor is package-private to a package the call site is outside of") {
          testAnonymousInstanceParse[examples.anonymous_instances.PackagePrivateConstructor] <==> Data.map(
            "result" -> Data("incompatible"),
            "reason" -> Data(
              "No accessible constructor for hearth.examples.anonymous_instances.PackagePrivateConstructor: " +
                "new hearth.examples.anonymous_instances.PackagePrivateConstructor(x: scala.Int)"
            )
          )
        }

        test("ClassifiedMethod.declaredIn names the parent declaring each method") {
          testAnonymousInstanceClassifiedMethodsWithMixins[
            examples.anonymous_instances.MixinA,
            examples.anonymous_instances.MixinB
          ] <==> Data.list(
            Data("fromA: MustOverride @ hearth.examples.anonymous_instances.MixinA"),
            Data("fromB: MustOverride @ hearth.examples.anonymous_instances.MixinB")
          )
          testAnonymousInstanceClassifiedMethodsWithMixins[
            examples.anonymous_instances.ClassWithMixins,
            examples.anonymous_instances.MixinB
          ] <==> Data.list(
            Data("abstractMethod: MustOverride @ hearth.examples.anonymous_instances.ClassWithMixins"),
            Data("fromA: MustOverride @ hearth.examples.anonymous_instances.MixinA"),
            Data("fromB: MustOverride @ hearth.examples.anonymous_instances.MixinB")
          )
        }

        test("unresolved diamond conflict names every parent with a conflicting implementation") {
          testAnonymousInstanceConstructNoOverridesWithMixins[
            examples.anonymous_instances.DiamondLeft,
            examples.anonymous_instances.DiamondRight
          ] <==>
            "errors: Diamond conflict for method 'method' — conflicting implementations from: " +
            "hearth.examples.anonymous_instances.DiamondLeft, hearth.examples.anonymous_instances.DiamondRight"
        }

        test("construct requires a constructor to be selected when there is a class parent") {
          testAnonymousInstanceConstructWithoutConstructor[examples.anonymous_instances.AbstractClassNoArgs] <==>
            "errors: Class parent requires a constructor selection but none was provided"
        }

        test("protected abstract methods must be overridden and can be") {
          testAnonymousInstanceParse[examples.classesedge.AITraitWithProtected] <==> Data.map(
            "result" -> Data("compatible"),
            "classParent" -> Data("<none>"),
            "traitParents" -> Data("hearth.examples.classesedge.AITraitWithProtected"),
            "mustOverride" -> Data("protectedMethod, publicMethod"),
            "mayOverride" -> Data("callProtected"),
            "cannotOverride" -> Data(""),
            "diamondConflicts" -> Data("")
          )
          testAnonymousInstanceConstruct[examples.classesedge.AITraitWithProtected] <==> "success"
        }

        test(
          "abstract vars are overridden with a getter and a setter on Scala 2, and rejected with a reason on Scala 3"
        ) {
          AnonymousInstanceFixtures.testAnonymousInstanceConstructVar <==> (
            if (LanguageVersion.byHearth.isScala3)
              "errors: Abstract var `abstractVar` cannot be implemented by an anonymous instance on Scala 3: " +
                "Scala 3 lets only a concrete `var` implement an abstract `var` (a getter/setter pair is rejected), " +
                "and a `var` cannot be synthesized with its setter by a macro"
            else "the-var"
          )
        }

        test("by-name parameters are passed to the override body") {
          AnonymousInstanceFixtures.testAnonymousInstanceConstructByName <==> "41"
        }
      }

      group("refined types and abstract type members") {
        import AnonymousInstanceFixtures.*
        import examples.anonymous_instances.{AlgWithAbstractTypeClass, AlgWithTypeBound, AlgWithTypeMember}

        test("abstract type members are listed, those fixed by a refinement marked as fixed") {
          testAnonymousInstanceTypeMembers[AlgWithTypeMember.Aux[Option, String]] <==> Data.map(
            "parents" -> Data("hearth.examples.anonymous_instances.AlgWithTypeMember[scala.Option]"),
            "mustOverride" -> Data("a"),
            "abstractTypeMembers" -> Data.list(
              Data.map(
                "name" -> Data("T"),
                "declaredIn" -> Data("hearth.examples.anonymous_instances.AlgWithTypeMember[scala.Option]"),
                "isFixed" -> Data(true),
                "isTypeConstructor" -> Data(false)
              )
            )
          )
          testAnonymousInstanceTypeMembers[AlgWithTypeBound[Option]] <==> Data.map(
            "parents" -> Data("hearth.examples.anonymous_instances.AlgWithTypeBound[scala.Option]"),
            "mustOverride" -> Data("t"),
            "abstractTypeMembers" -> Data.list(
              Data.map(
                "name" -> Data("T"),
                "declaredIn" -> Data(
                  "hearth.examples.anonymous_instances.AlgWithTypeBound[scala.Option]"
                ),
                "isFixed" -> Data(false),
                "isTypeConstructor" -> Data(false)
              )
            )
          )
          testAnonymousInstanceTypeMembers[AlgWithAbstractTypeClass.Aux[Option, Ordering]] <==> Data.map(
            "parents" -> Data("hearth.examples.anonymous_instances.AlgWithAbstractTypeClass[scala.Option]"),
            "mustOverride" -> Data("a"),
            "abstractTypeMembers" -> Data.list(
              Data.map(
                "name" -> Data("TC"),
                "declaredIn" -> Data("hearth.examples.anonymous_instances.AlgWithAbstractTypeClass[scala.Option]"),
                "isFixed" -> Data(true),
                "isTypeConstructor" -> Data(true)
              )
            )
          )
        }

        test("a type member fixed by a refinement written through an alias is defined in the instance") {
          testAnonymousInstanceRefinedTypeMemberThroughAlias <==> "Some(42)"
        }

        test("a type member fixed by a refinement written inline is defined in the instance") {
          testAnonymousInstanceRefinedTypeMemberInline <==> "Some(42!)"
        }

        test("a bounded type member is defined by a refinement or by an alias given to construct") {
          testAnonymousInstanceBoundedTypeMember <==> "List(Circle)|List(Square)"
        }

        test("a type constructor member fixed by a refinement is defined in the instance") {
          testAnonymousInstanceRefinedTypeConstructorMember <==> "Some(3)"
        }

        test("a type member is defined as the member of the wrapped instance") {
          testAnonymousInstanceTypeMemberFromSource(AlgWithTypeMember.ofList("x", "y")) <==> "Some(x)"
        }

        test("a type constructor member is defined as the member of the wrapped instance") {
          testAnonymousInstanceTypeConstructorMemberFromSource(AlgWithAbstractTypeClass.ofOrdering) <==> "constructed"
        }

        test("a type member applied to an alias type constructor that is not a class is kept in the signature") {
          testAnonymousInstanceAliasTypeConstructor(examples.anonymous_instances.ErasedWitness.typeMemberAlg) <==>
            "aa|bbb"
        }

        test("a forwarding body casting its arguments to the expected types compiles for a type-constructor member") {
          import examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering
          val forwarding = testAnonymousInstanceForwardCastingInQuote(AlgWithTypeClassMemberAndOrdering.ofOrdering)
          implicit val intTypeClass: forwarding.TC[Int] = Ordering.Int.asInstanceOf[forwarding.TC[Int]]
          (forwarding.a(1).toString + "|" + forwarding.b(2).toString) <==> "Some(a:1)|Some(b:2)"
        }

        test("parameters whose type is an abstract type-constructor member are listed") {
          testAnonymousInstanceOverriddenParameters[
            examples.anonymous_instances.AlgWithTypeClassMemberAndOrdering[Option]
          ] <==> Data.map(
            "a" -> Data("(t)(evidence)"),
            "b" -> Data("(t)(evidence)")
          )
        }

        test("an abstract type member without a definition is reported") {
          testAnonymousInstanceConstruct[AlgWithTypeMember[Option]] <==>
            "errors: Missing definition of abstract type member: T (declared in " +
            "hearth.examples.anonymous_instances.AlgWithTypeMember[scala.Option]); define it with the " +
            "`typeMemberDefinitions` of `construct`, or fix it with a refinement of the instantiated type"
        }
      }
    }
  }
}

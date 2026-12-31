package hearth
package typed

import hearth.data.Data

/** An opaque type expanded within its defining scope, where it is transparent. */
object OpaqueTypeScope {
  opaque type ScopedName = String
  object ScopedName {
    def toLowerCaseAvailability: Data = MethodsFixtures.testMethodAvailability[ScopedName]("toLowerCase")
  }
}

/** Macro implementation is in [[MethodsFixturesImpl]] */
final class MethodsScala3Spec extends MacroSuite {

  group("typed.Methods") {

    group("type Method") {

      group("methods: inherited constructor-val fields") {
        import MethodsFixtures.testAccessorMetadata

        test("are listed as available, inherited accessors (not the subclass's private param-accessor plumbing)") {
          // `id` (from AbstractIdStatusEntity) and `status` (from StatusEntity) are public inherited vals; the subclass
          // re-takes them as constructor params passed to super, which Scala 3 keeps as private[this] param accessors —
          // those must not shadow the genuine public inherited accessors.
          val expected = Data.list(
            Data.map(
              "isVal" -> Data(true),
              "isInherited" -> Data(true),
              "isAvailable(Everywhere)" -> Data(true)
            )
          )
          testAccessorMetadata[examples.methods.IdStatusEntity]("id") <==> expected
          testAccessorMetadata[examples.methods.IdStatusEntity]("status") <==> expected
        }
      }

      group(
        "opaque types: representation's members are listed, but only available where the opaque type is transparent"
      ) {
        import MethodsFixtures.testMethodAvailability
        val available = Data.map("Everywhere" -> Data(true), "AtCallSite" -> Data(true), "Anywhere" -> Data(true))
        val unavailable = Data.map("Everywhere" -> Data(false), "AtCallSite" -> Data(false), "Anywhere" -> Data(true))

        test("for opaque type without a bound, the representation's members are unavailable") {
          testMethodAvailability[examples.unions.OpaqueName]("toLowerCase") <==> unavailable
          testMethodAvailability[examples.unions.OpaqueName]("length") <==> unavailable
        }

        test("for opaque type without a bound, the members of Any stay available") {
          testMethodAvailability[examples.unions.OpaqueName]("toString") <==> available
          testMethodAvailability[examples.unions.OpaqueName]("hashCode") <==> available
          testMethodAvailability[examples.unions.OpaqueName]("equals") <==> available
        }

        test("for opaque type bounded by its representation, the members of the bound are available") {
          testMethodAvailability[examples.unions.BoundedOpaqueName]("toLowerCase") <==> available
          testMethodAvailability[examples.unions.BoundedOpaqueName]("length") <==> available
        }

        test("within the opaque type's defining scope, the representation's members are available") {
          OpaqueTypeScope.ScopedName.toLowerCaseAvailability <==> available
        }
      }

      group(
        "constructors: Method.{primaryConstructorOf[A], defaultConstructorOf[A], constructorsOf[A]}, returns preprocessed constructors"
      ) {
        import MethodsFixtures.testConstructorsExtraction

        test("for small tuple (Tuple2)") {
          testConstructorsExtraction[(Int, String)] <==> Data.map(
            "primaryConstructor" -> Data("(_1: scala.Int, _2: java.lang.String)"),
            "defaultConstructor" -> Data("<no default constructor>"),
            "constructors" -> Data.list(Data("(_1: scala.Int, _2: java.lang.String)"))
          )
        }

        test("for opaque type over a class with constructors") {
          // the underlying java.lang.String's constructors must not leak through the opaque type
          testConstructorsExtraction[examples.unions.OpaqueName] <==> Data.map(
            "primaryConstructor" -> Data("<no primary constructor>"),
            "defaultConstructor" -> Data("<no default constructor>"),
            "constructors" -> Data.list()
          )
        }

        test("for TupleXXL (23+ elements)") {
          val elements =
            "(_1: scala.Int, _2: java.lang.String, _3: scala.Boolean, _4: scala.Long, _5: scala.Float, _6: scala.Double, " +
              "_7: scala.Char, _8: scala.Byte, _9: scala.Short, _10: scala.Int, _11: java.lang.String, _12: scala.Boolean, " +
              "_13: scala.Long, _14: scala.Float, _15: scala.Double, _16: scala.Char, _17: scala.Byte, _18: scala.Short, " +
              "_19: scala.Int, _20: java.lang.String, _21: scala.Boolean, _22: scala.Int, _23: java.lang.String)"
          // A 23-element tuple is typed as a `*:` chain, whose class constructor cannot be called, so the constructor
          // is the synthetic one taking every element.
          testConstructorsExtraction[
            (
                Int,
                String,
                Boolean,
                Long,
                Float,
                Double,
                Char,
                Byte,
                Short,
                Int,
                String,
                Boolean,
                Long,
                Float,
                Double,
                Char,
                Byte,
                Short,
                Int,
                String,
                Boolean,
                Int,
                String
            )
          ] <==> Data.map(
            "primaryConstructor" -> Data(elements),
            "defaultConstructor" -> Data("<no default constructor>"),
            "constructors" -> Data.list(Data(elements))
          )
        }
      }

      group("methods: Method.methodsOf[A], returns preprocessed methods for tuples") {
        import MethodsFixtures.testMethodsExtraction

        test("for small tuple (Tuple2)") {
          val methods = testMethodsExtraction[(Int, String)](
            "clone",
            "equals",
            "finalize",
            "getClass",
            "hashCode",
            "notify",
            "notifyAll",
            "toString",
            "wait",
            "asInstanceOf",
            "isInstanceOf",
            "synchronized",
            "==",
            "!=",
            "eq",
            "ne",
            "##"
          )
          val methodsMap = methods.asMap.get
          assert(methodsMap.nonEmpty, "Tuple2 should have methods")
          assert(methodsMap.contains("_1"), "Tuple2 should have _1 accessor")
          assert(methodsMap.contains("_2"), "Tuple2 should have _2 accessor")
        }

        test("for TupleXXL (23+ elements)") {
          // A 23-element tuple is typed as a `*:` chain: its members plus the synthetic accessors `_1`..`_23`.
          val methods = testMethodsExtraction[
            (
                Int,
                String,
                Boolean,
                Long,
                Float,
                Double,
                Char,
                Byte,
                Short,
                Int,
                String,
                Boolean,
                Long,
                Float,
                Double,
                Char,
                Byte,
                Short,
                Int,
                String,
                Boolean,
                Int,
                String
            )
          ](
            "clone",
            "equals",
            "finalize",
            "getClass",
            "hashCode",
            "notify",
            "notifyAll",
            "toString",
            "wait",
            "asInstanceOf",
            "isInstanceOf",
            "synchronized",
            "==",
            "!=",
            "eq",
            "ne",
            "##"
          )
          val methodsMap = methods.asMap.get
          assert(methodsMap.nonEmpty, "TupleXXL should have methods")
          assert(methodsMap.contains("_1") && methodsMap.contains("_23"), "TupleXXL should have _1.._23 accessors")
        }
      }

      group("Method.select: givens") {
        import MethodsFixtures.{testMethodSelect, testMethodSelectAgrees}

        test("implicitOnly selects named, anonymous and inherited givens and implicit objects") {
          val S = "hearth.examples.givens.ShowInstances.type"
          def selectedByName(isImplicit: Boolean)(signature: String): Data = {
            val implicitOnes = if isImplicit then Data.list(Data(signature)) else Data.list()
            Data.map(
              "toList" -> Data.list(Data(signature)),
              "toUntypedList" -> Data.list(Data(signature)),
              "implicitOnly.toList" -> implicitOnes,
              "implicitOnly.toUntypedList" -> implicitOnes
            )
          }
          val implicitNames =
            Data.list(Data("ShowBoolean"), Data("given_Show_String"), Data("showInt"), Data("showList"))
          testMethodSelect[examples.givens.ShowInstances.type]("showInt", "showList", "notGiven") <==> Data.map(
            "named" -> Data.map(
              "showInt" -> selectedByName(isImplicit = true)(
                s"$S: implicit final lazy val showInt: hearth.examples.givens.Show[scala.Int]"
              ),
              "showList" -> selectedByName(isImplicit = true)(
                s"$S: implicit final def showList[A](item: hearth.examples.givens.Show[A]): hearth.examples.givens.Show[scala.collection.immutable.List[A]]"
              ),
              "notGiven" -> selectedByName(isImplicit = false)(
                s"$S: def notGiven: hearth.examples.givens.Show[scala.Long]"
              )
            ),
            "implicitOnly names" -> implicitNames,
            "implicitOnly.toUntypedList names" -> implicitNames,
            "constructors" -> Data.list(Data(s"new $S()")),
            "constructors.toUntypedList" -> Data.list(Data(s"new $S()"))
          )
        }

        test("select lists the same givens as filtering the full listings") {
          testMethodSelectAgrees[examples.givens.ShowInstances.type] <==> Data.map(
            "differing before the full listings" -> Data.list(),
            "differing after the full listings" -> Data.list(),
            "select.toList == unsortedMethodsOf" -> Data(true),
            "select.sorted.toList == methodsOf" -> Data(true),
            "select.toUntypedList == unsortedMethods" -> Data(true),
            "select.sorted.toUntypedList == methods" -> Data(true),
            "select.constructors.toList == constructorsOf" -> Data(true),
            "select.constructors.toUntypedList == constructors" -> Data(true),
            "select.constructors.sorted.toList contains constructorsOf" -> Data(true)
          )
        }
      }

      group("isImplicit: given/using detection in Scala 3") {
        import MethodsFixtures.testMethodsExtraction
        import MethodsFixtures.testParameterProperties

        test("method-level isImplicit for given instance") {
          val methods = testMethodsExtraction[examples.methods.WithGivens](
            "clone",
            "equals",
            "finalize",
            "getClass",
            "hashCode",
            "notify",
            "notifyAll",
            "toString",
            "wait",
            "asInstanceOf",
            "isInstanceOf",
            "synchronized",
            "==",
            "!=",
            "eq",
            "ne",
            "##"
          )
          val methodsMap = methods.asMap.get
          val givenValue = methodsMap("givenValue").asMap.get
          assert(givenValue("isImplicit") == Data(true), s"given instance should be implicit, got: $givenValue")
        }

        test("method-level isImplicit for method with using param is false") {
          val methods = testMethodsExtraction[examples.methods.WithGivens](
            "clone",
            "equals",
            "finalize",
            "getClass",
            "hashCode",
            "notify",
            "notifyAll",
            "toString",
            "wait",
            "asInstanceOf",
            "isInstanceOf",
            "synchronized",
            "==",
            "!=",
            "eq",
            "ne",
            "##"
          )
          val methodsMap = methods.asMap.get
          val method = methodsMap("methodWithUsingParam(Int)").asMap.get
          assert(
            method("isImplicit") == Data(false),
            s"method with using param should not itself be implicit, got: $method"
          )
        }

        test("parameter-level isImplicit for using parameter") {
          testParameterProperties[examples.methods.WithGivens]("methodWithUsingParam") <==> Data.map(
            "x" -> Data.map(
              "isImplicit" -> Data(true),
              "hasDefault" -> Data(false),
              "isByName" -> Data(false),
              "isVararg" -> Data(false),
              "byNameUnderlying" -> Data("<none>")
            )
          )
        }
      }

      group("methods: extension methods on Scala 3 types") {
        import MethodsFixtures.testMethodProperties

        test("a member of an opaque type's representation, outside the opaque scope, builds into a Left") {
          import examples.opaquevec.OpaqueVec

          // Outside `opaquevec` an `OpaqueVec` has no `x`, so a call cannot be built - but the result is not a crash.
          MethodsFixtures.testBuildNullaryMethodsNamed(OpaqueVec(1.0, 2.0), "x") <==> Data.list(Data("Left"))
        }

        test("an extension method in the companion takes its receiver as the first parameter list") {
          import examples.methods.VecWithExtensionCopy

          MethodsFixtures.testMethodSignatures[VecWithExtensionCopy]("copy") <==> Data.list(
            Data(
              "hearth.examples.methods.VecWithExtensionCopy: def copy(v: hearth.examples.methods.VecWithExtensionCopy)(x: scala.Double = <default>, y: scala.Double = <default>): hearth.examples.methods.VecWithExtensionCopy"
            )
          )
          // The default of `y` reads the receiver. The expected text comes from the same `toString`, because Scala.js
          // prints `11.0` as `11`.
          MethodsFixtures.testCallWithReceiverAndX(new VecWithExtensionCopy(1.0, 2.0), "copy", 11.0) <==>
            new VecWithExtensionCopy(11.0, 2.0).toString
        }

        test("for IArray[Int] extension method (should not crash)") {
          // Extension methods' receiver parameter must be dropped from parameters and type resolution, or the macro
          // expansion crashes.
          val methods = testMethodProperties[IArray[Int]]("length")
          val methodsMap = methods.asMap.get
          assert(methodsMap.nonEmpty, "IArray[Int] should have 'length' extension method")
        }
      }
    }

  }

  group("methods: using clauses") {

    test("a using clause is a separate parameter list of implicit parameters, filled like any other") {
      val sig =
        "hearth.examples.methods.WithUsingClauses: def curriedUsing(a: scala.Int)(b: scala.Int): scala.Int"
      MethodsFixtures.testMethodSignatures[examples.methods.WithUsingClauses]("curriedUsing") <==> Data.list(Data(sig))
      MethodsFixtures.testMethodParameters[examples.methods.WithUsingClauses]("curriedUsing") <==> Data.list(
        Data.list(
          Data.list(
            Data.map(
              "name" -> Data("a"),
              "param.name" -> Data("a"),
              "index" -> Data(0),
              "tpe" -> Data("scala.Int"),
              "hasDefault" -> Data(false),
              "defaultValue" -> Data("<none>"),
              "isByName" -> Data(false),
              "byNameUnderlying" -> Data("<none>"),
              "isVararg" -> Data(false),
              "isImplicit" -> Data(false)
            )
          ),
          Data.list(
            Data.map(
              "name" -> Data("b"),
              "param.name" -> Data("b"),
              "index" -> Data(1),
              "tpe" -> Data("scala.Int"),
              "hasDefault" -> Data(false),
              "defaultValue" -> Data("<none>"),
              "isByName" -> Data(false),
              "byNameUnderlying" -> Data("<none>"),
              "isVararg" -> Data(false),
              "isImplicit" -> Data(true)
            )
          )
        )
      )
      MethodsFixtures
        .testChainWalk(new examples.methods.WithUsingClauses)("curriedUsing")(1, 2)
        .asMap
        .get(
          "result"
        ) <==> Data("3")
    }
  }
}

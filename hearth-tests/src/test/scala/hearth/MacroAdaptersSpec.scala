package hearth

import hearth.data.Data
import hearth.examples.adapters.*

final class MacroAdaptersSpec extends MacroSuite {

  group("@MacroAdapters with MacroAdapters.forward") {
    import MacroAdaptersFixtures.*

    test("forwards an entry point without parameters") {
      noParameters <==> Data("no parameters")
    }

    test("forwards type parameters in order, with a Type for each") {
      typeParameters[Int, List[String], AdapterSubject] <==> Data.list(
        Data("scala.Int"),
        Data("scala.collection.immutable.List[java.lang.String]"),
        Data("hearth.examples.adapters.AdapterSubject")
      )
    }

    test("forwards value parameters as Exprs") {
      valueParameters(
        AdapterSubject("a"),
        "subject"
      ) <==> "subject: AdapterSubject(a) (hearth.examples.adapters.AdapterSubject)"
    }

    test("forwards implicit/using parameters as ordinary Exprs") {
      implicit val config: AdapterConfig = AdapterConfig(" | ")
      implicitConfig(42L) <==> "42 | 42"
    }

    test("flattens multiple parameter lists (also when a parameter is called c)") {
      multipleParameterLists(1)("two")(true) <==> "1/two/true"
    }

    test("forwards a by-name parameter as an Expr of its type") {
      byNameParameter(40 + 2) <==> "by-name 42"
    }

    test("gives a Type.Ctor1 for an F[_] type parameter") {
      ctor1[Option] <==> Data("scala.Option[scala.Int]")
    }

    test("gives a Type.Ctor2 for an F[_, _] type parameter") {
      ctor2[Either] <==> Data("scala.util.Either[scala.Int, java.lang.String]")
    }

    test("gives a Type.CtorK1 for an Alg[_[_]] type parameter") {
      ctorK1[AdapterAlgebra] <==> Data("hearth.examples.adapters.AdapterAlgebra[scala.Option]")
    }

    test("mixes type parameters of different kinds") {
      mixedKinds[List, Long, Map] <==> Data.list(
        Data("scala.collection.immutable.List[scala.Long]"),
        Data("scala.Long"),
        Data("scala.collection.immutable.Map[scala.Long, java.lang.String]")
      )
    }

    test("accepts a shared method returning a subtype of the entry point's result") {
      resultSubtype[Int]("value: ").show(5) <==> "value: 5"
    }

    test("generates a separate implementation for each overload") {
      overloaded(1) <==> "Int 1"
      overloaded("one") <==> "String one"
    }

    test("does not need the type parameters to be used by the shared method") {
      phantomTypeParameter[AdapterSubject] <==> Data("phantom")
    }

    test("leaves methods without MacroAdapters.forward alone") {
      notGenerated <==> "methods without MacroAdapters.forward are left alone"
    }
  }

  group("@MacroAdapters with varargs, explicit calls and the holder's type parameters") {
    import MacroAdaptersFixtures.*

    test("forwards varargs as VarArgs, written out or passed as a sequence") {
      sumValues("written", 1, 2, 3) <==> "written: 6 (3 written out)"
      sumValues("sequence", List(4, 5)*) <==> "sequence: 9 (passed as a sequence)"
    }

    test("forwards exactly the type parameters and parameters listed in an explicit call") {
      explicitCall[Int, String](1, "two", 3) <==> "two/1 (java.lang.String, scala.Int)"
      explicitTypesOnly[AdapterSubject, Long] <==> Data("phantom")
    }

    test("passes each parenthesized group of an explicit call as a separate parameter list") {
      explicitLists(1, "two") <==> "1 then two"
    }

    test("lets overloads with different type parameters forward to one shared method") {
      factoryResult(() => 1L) <==> "scala.Long from true"
      factoryResult((s: String) => s.length) <==> "scala.Int from true"
    }

    test("passes the type parameters of an annotated class before the method's own") {
      new MacroAdaptersGenericHolder[Short].withOwn[String, Long] <==> Data.list(
        Data("scala.Short"),
        Data("java.lang.String"),
        Data("scala.Long")
      )
    }
  }

  group("@MacroAdapters with implicit classes (Scala 2) and extension methods (Scala 3)") {
    import MacroAdaptersFixtures.*

    test("passes the receiver as the first parameter, and its type parameters first") {
      AdapterSubject("a").describeReceiver("subject") <==>
        "subject: AdapterSubject(a) (hearth.examples.adapters.AdapterSubject)"
    }

    test("evaluates the receiver once, where the user wrote it") {
      var evaluated = 0
      def subject() = { evaluated += 1; AdapterSubject("b") }
      subject().describeReceiver("once") <==> "once: AdapterSubject(b) (hearth.examples.adapters.AdapterSubject)"
      Data(evaluated) <==> Data(1)
    }

    test("passes a receiver whose type is built from the type parameters") {
      List(1, 2, 3).describeList <==> "1, 2, 3 (scala.Int)"
    }

    test("lets an explicit call refer to the receiver by its name") {
      AdapterSubject("c").labelFirst(
        42L
      ) <==> "42/AdapterSubject(c) (scala.Long, hearth.examples.adapters.AdapterSubject)"
    }

    test("supports string interpolators with varargs") {
      val name = "world"
      adapt"hello $name, ${1 + 1}" <==> "hello world, 2 (2 arguments)"
    }
  }

  group("@MacroAdapters with whitebox macros (transparent inline def on Scala 3)") {

    test("makes a single entry point whitebox with forward(..., whitebox = true)") {
      val result: Data = MacroAdaptersFixtures.whiteboxEntryPoint
      result <==> Data("no parameters")
    }

    test("makes every entry point whitebox with @MacroAdapters(whitebox = true)") {
      val result: Data = MacroAdaptersWhiteboxFixtures.whiteboxResult[Short, Option[Byte], AdapterSubject]
      result <==> Data.list(
        Data("scala.Short"),
        Data("scala.Option[scala.Byte]"),
        Data("hearth.examples.adapters.AdapterSubject")
      )
    }

    test("lets forward(..., whitebox = false) keep an entry point of a whitebox holder blackbox") {
      val errors = compileErrors("val result: hearth.data.Data = hearth.MacroAdaptersWhiteboxFixtures.blackboxResult")
      assert(errors.contains("hearth.data.Data"), errors)
    }
  }

  group("@MacroAdapters on a trait mixed into companion objects") {

    test("works for a trait mixed into the package object of its own package") {
      hearth.examples.adapterspkg.fromPackageObject <==> Data("no parameters")
    }

    test("generates an implicit derivation in the companion's implicit scope") {
      implicitly[AdapterShow[AdapterDerived]].show(AdapterDerived(1)) <==>
        "hearth.examples.adapters.AdapterDerived(AdapterDerived(1))"
    }
  }
}

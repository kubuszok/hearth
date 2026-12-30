package hearth

import hearth.data.Data
import hearth.examples.adapters.*

final class CrossMacroSpec extends MacroSuite {

  group("@CrossMacro entry points calling a @CrossMacroBundle trait") {
    import CrossMacroFixtures.*

    test("call a bundle method without parameters") {
      noParameters <==> Data("no parameters")
    }

    test("pass type parameters, with a Type for each") {
      typeParameters[Int, List[String], AdapterSubject] <==> Data.list(
        Data("scala.Int"),
        Data("scala.collection.immutable.List[java.lang.String]"),
        Data("hearth.examples.adapters.AdapterSubject")
      )
    }

    test("pass type arguments of the entry point's choice") {
      otherTypeArguments[Short, Long] <==> Data.list(
        Data("scala.Long"),
        Data("scala.Short"),
        Data("scala.Int")
      )
      factoryResult(() => 1L) <==> "scala.Long from true"
      factoryResult((s: String) => s.length) <==> "scala.Int from true"
    }

    test("pass value parameters as Exprs") {
      valueParameters(
        AdapterSubject("a"),
        "subject"
      ) <==> "subject: AdapterSubject(a) (hearth.examples.adapters.AdapterSubject)"
    }

    test("pass implicit parameters as Exprs, in their own parameter list") {
      implicit val config: AdapterConfig = AdapterConfig(" | ")
      implicitConfig(42L) <==> "42 | 42"
    }

    test("pass multiple parameter lists (also when a parameter is called c)") {
      multipleParameterLists(1)("two")(true) <==> "1/two/true"
    }

    test("pass a by-name parameter as an Expr of its type") {
      byNameParameter(40 + 2) <==> "by-name 42"
    }

    test("pass arguments as written, not evaluated into values first") {
      val value = 21
      argumentAsWritten(value * 2) <==> "value.*(2)"
      Data(value) <==> Data(21)
    }

    test("give a Type.Ctor1 for an F[_] type parameter") {
      ctor1[Option] <==> Data("scala.Option[scala.Int]")
    }

    test("give a Type.Ctor2 for an F[_, _] type parameter") {
      ctor2[Either] <==> Data("scala.util.Either[scala.Int, java.lang.String]")
    }

    test("give a Type.CtorK1 for an Alg[_[_]] type parameter") {
      ctorK1[AdapterAlgebra] <==> Data("hearth.examples.adapters.AdapterAlgebra[scala.Option]")
    }

    test("mix type parameters of different kinds") {
      mixedKinds[List, Long, Map] <==> Data.list(
        Data("scala.collection.immutable.List[scala.Long]"),
        Data("scala.Long"),
        Data("scala.collection.immutable.Map[scala.Long, java.lang.String]")
      )
    }

    test("accept a bundle method returning a subtype of the entry point's result") {
      resultSubtype[Int]("value: ").show(5) <==> "value: 5"
    }

    test("let overloaded entry points call different bundle methods") {
      overloaded(1) <==> "Int 1"
      overloaded("one") <==> "String one"
    }

    test("do not need the type parameters to have a Type") {
      phantomTypeParameter[AdapterSubject] <==> Data("phantom")
    }

    test("leave methods without @CrossMacro alone") {
      notGenerated <==> "methods without @CrossMacro are left alone"
    }

    test("pass varargs as VarArgs, written out or passed as a sequence") {
      sumValues("written", 1, 2, 3) <==> "written: 6 (3 written out)"
      sumValues("sequence", List(4, 5)*) <==> "sequence: 9 (passed as a sequence)"
    }
  }

  group("@CrossMacro entry points in classes, traits and other compilations") {

    test("see the type parameters of the enclosing class") {
      new CrossMacroGenericHolder[Short].withOwn[String, Long] <==> Data.list(
        Data("scala.Short"),
        Data("java.lang.String"),
        Data("scala.Long")
      )
    }

    test("work in an object, a trait and a class, also in a file that does not import the macros feature") {
      import hearth.examples.adaptersnoimport.*
      ObjectHolder.noParameters <==> Data("no parameters")
      ObjectHolder.phantom[Int] <==> Data("phantom")
      TraitHolderInstance.noParameters <==> Data("no parameters")
      ClassHolder.instance.noParameters <==> Data("no parameters")
    }

    test("work in a trait mixed into the package object of its own package") {
      hearth.examples.adapterspkg.fromPackageObject <==> Data("no parameters")
    }

    test("provide an implicit derivation from a trait mixed into a companion") {
      implicitly[AdapterShow[AdapterDerived]].show(AdapterDerived(1)) <==>
        "hearth.examples.adapters.AdapterDerived(AdapterDerived(1))"
    }

    test("work in another compilation than the bundle trait") {
      implicit val config: AdapterConfig = AdapterConfig(" & ")
      CrossMacroOtherModule.typeParameters[Int, String, Long] <==> Data.list(
        Data("scala.Int"),
        Data("java.lang.String"),
        Data("scala.Long")
      )
      CrossMacroOtherModule.implicitConfig("x") <==> "x & x"
      val refined: Data = CrossMacroOtherModule.whiteboxResult[Int, Int, Int]
      refined <==> Data.list(Data("scala.Int"), Data("scala.Int"), Data("scala.Int"))
    }
  }

  group("@CrossMacro entry points in implicit classes (extension methods on Scala 3)") {
    import CrossMacroFixtures.*

    test("pass the receiver as the first argument") {
      AdapterSubject("a").describeReceiver("subject") <==>
        "subject: AdapterSubject(a) (hearth.examples.adapters.AdapterSubject)"
    }

    test("evaluate the receiver once, where the user wrote it") {
      var evaluated = 0
      def subject() = { evaluated += 1; AdapterSubject("b") }
      subject().describeReceiver("once") <==> "once: AdapterSubject(b) (hearth.examples.adapters.AdapterSubject)"
      Data(evaluated) <==> Data(1)
    }

    test("pass a receiver whose type is built from the type parameters") {
      List(1, 2, 3).describeList <==> "1, 2, 3 (scala.Int)"
    }

    test("keep the other members of the implicit class") {
      AdapterSubject("c").notAnEntryPoint <==> "other members of the implicit class stay"
    }

    test("support string interpolators with varargs") {
      val name = "world"
      adapt"hello $name, ${1 + 1}" <==> "hello world, 2 (2 arguments)"
    }
  }

  group("@CrossMacro entry points with .whitebox (transparent inline def on Scala 3)") {

    test("refine the result type of a whitebox entry point") {
      val result: Data = CrossMacroWhiteboxFixtures.whiteboxResult[Short, Option[Byte], AdapterSubject]
      result <==> Data.list(
        Data("scala.Short"),
        Data("scala.Option[scala.Byte]"),
        Data("hearth.examples.adapters.AdapterSubject")
      )
    }

    test("keep the result type of a blackbox entry point") {
      val errors = compileErrors("val result: hearth.data.Data = hearth.CrossMacroWhiteboxFixtures.blackboxResult")
      assert(errors.contains("hearth.data.Data"), errors)
    }
  }
}

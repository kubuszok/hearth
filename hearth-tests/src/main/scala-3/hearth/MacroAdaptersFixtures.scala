package hearth

import hearth.data.Data
import hearth.examples.adapters.{AdapterConfig, AdapterShow}

import scala.annotation.unused
import scala.quoted.*

final private class MacroAdaptersFixtures(q: Quotes) extends MacroCommonsScala3(using q), MacroAdaptersFixturesImpl

@MacroAdapters
object MacroAdaptersFixtures {

  inline def noParameters: Data = MacroAdapters.forward[MacroAdaptersFixtures]("noParameters")

  inline def typeParameters[A, B, C]: Data = MacroAdapters.forward[MacroAdaptersFixtures]("typeParameters")

  inline def valueParameters[A](inline value: A, label: String): String =
    MacroAdapters.forward[MacroAdaptersFixtures]("valueParameters")

  inline def implicitConfig[A](value: A)(using config: AdapterConfig): String =
    MacroAdapters.forward[MacroAdaptersFixtures]("implicitConfig")

  inline def multipleParameterLists(a: Int)(b: String)(c: Boolean): String =
    MacroAdapters.forward[MacroAdaptersFixtures]("multipleParameterLists")

  inline def byNameParameter(value: => Int): String = MacroAdapters.forward[MacroAdaptersFixtures]("byNameParameter")

  inline def ctor1[F[_]]: Data = MacroAdapters.forward[MacroAdaptersFixtures]("ctor1")

  inline def ctor2[F[_, _]]: Data = MacroAdapters.forward[MacroAdaptersFixtures]("ctor2")

  inline def ctorK1[Alg[_[_]]]: Data = MacroAdapters.forward[MacroAdaptersFixtures]("ctorK1")

  inline def mixedKinds[F[_], A, G[_, _]]: Data = MacroAdapters.forward[MacroAdaptersFixtures]("mixedKinds")

  inline def resultSubtype[A](prefix: String): AdapterShow[A] =
    MacroAdapters.forward[MacroAdaptersFixtures]("resultSubtype")

  inline def overloaded(value: Int): String = MacroAdapters.forward[MacroAdaptersFixtures]("overloadedInt")

  inline def overloaded(value: String): String = MacroAdapters.forward[MacroAdaptersFixtures]("overloadedString")

  inline def phantomTypeParameter[A]: Data = MacroAdapters.forward[MacroAdaptersFixtures]("phantomTypeParameter")

  def notGenerated: String = "methods without MacroAdapters.forward are left alone"

  inline def sumValues(label: String, inline values: Int*): String =
    MacroAdapters.forward[MacroAdaptersFixtures]("sumValues")

  inline def explicitCall[A, B](a: A, b: B, @unused ignored: Int): String =
    MacroAdapters.forward[MacroAdaptersFixtures]("swapped[B, A](b, a)")

  inline def explicitLists(a: Int, b: String): String = MacroAdapters.forward[MacroAdaptersFixtures]("curried(a)(b)")

  inline def explicitTypesOnly[A, B]: Data = MacroAdapters.forward[MacroAdaptersFixtures]("phantomTypeParameter[B]")

  inline def factoryResult[R](factory: () => R): String =
    MacroAdapters.forward[MacroAdaptersFixtures]("factoryResult[R](factory)")

  inline def factoryResult[A, R](factory: A => R): String =
    MacroAdapters.forward[MacroAdaptersFixtures]("factoryResult[R](factory)")

  extension [A](value: A) {

    inline def describeReceiver(label: String): String =
      MacroAdapters.forward[MacroAdaptersFixtures]("describeReceiver")

    inline def labelFirst[L](label: L): String =
      MacroAdapters.forward[MacroAdaptersFixtures]("swapped[L, A](label, value)")
  }

  extension [A](list: List[A]) {

    inline def describeList: String = MacroAdapters.forward[MacroAdaptersFixtures]("describeList")
  }

  extension (inline context: StringContext) {

    inline def adapt(inline args: Any*): String = MacroAdapters.forward[MacroAdaptersFixtures]("interpolate")
  }
}

// Variant, to check that the class's type parameters can become the implementation's.
@MacroAdapters
final class MacroAdaptersGenericHolder[+A] {

  inline def withOwn[B, C]: Data = MacroAdapters.forward[MacroAdaptersFixtures]("typeParameters")
}

// The blackbox entry points of an object whose other entry points are whitebox.
@MacroAdapters
trait MacroAdaptersBlackboxPart {

  inline def blackboxResult: Any = MacroAdapters.forward[MacroAdaptersFixtures]("noParameters")
}

@MacroAdapters(MacroAdapters.Whitebox)
object MacroAdaptersWhiteboxFixtures extends MacroAdaptersBlackboxPart {

  transparent inline def whiteboxResult[A, B, C]: Any = MacroAdapters.forward[MacroAdaptersFixtures]("typeParameters")
}

@MacroAdapters
trait MacroAdaptersCompanionCompat {

  inline given derived[A]: AdapterShow[A] = MacroAdapters.forward[MacroAdaptersFixtures]("derivedShow")
}

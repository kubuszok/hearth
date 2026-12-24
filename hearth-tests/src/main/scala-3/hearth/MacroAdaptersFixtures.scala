package hearth

import hearth.data.Data
import hearth.examples.adapters.{AdapterConfig, AdapterShow}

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

  transparent inline def whiteboxEntryPoint: Any =
    MacroAdapters.forward[MacroAdaptersFixtures]("noParameters", whitebox = true)

  def notGenerated: String = "methods without MacroAdapters.forward are left alone"
}

@MacroAdapters(whitebox = true)
object MacroAdaptersWhiteboxFixtures {

  transparent inline def whiteboxResult[A, B, C]: Any = MacroAdapters.forward[MacroAdaptersFixtures]("typeParameters")

  inline def blackboxResult: Any = MacroAdapters.forward[MacroAdaptersFixtures]("noParameters", whitebox = false)
}

@MacroAdapters
trait MacroAdaptersCompanionCompat {

  inline given derived[A]: AdapterShow[A] = MacroAdapters.forward[MacroAdaptersFixtures]("derivedShow")
}

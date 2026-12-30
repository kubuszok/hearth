package hearth

import hearth.data.Data
import hearth.examples.adapters.{AdapterConfig, AdapterShow}

import scala.annotation.unused
import scala.language.experimental.macros
import scala.reflect.macros.{blackbox, whitebox}

// Final, like most bundles: the generated glue creates the bundle instead of extending it.
final private class MacroAdaptersFixtures(val c: blackbox.Context)
    extends MacroCommonsScala2
    with MacroAdaptersFixturesImpl

@MacroAdapters
object MacroAdaptersFixtures {

  def noParameters: Data = MacroAdapters.forward[MacroAdaptersFixtures]("noParameters")

  def typeParameters[A, B, C]: Data = MacroAdapters.forward[MacroAdaptersFixtures]("typeParameters")

  def valueParameters[A](value: A, label: String): String =
    MacroAdapters.forward[MacroAdaptersFixtures]("valueParameters")

  def implicitConfig[A](value: A)(implicit config: AdapterConfig): String =
    MacroAdapters.forward[MacroAdaptersFixtures]("implicitConfig")

  def multipleParameterLists(a: Int)(b: String)(c: Boolean): String =
    MacroAdapters.forward[MacroAdaptersFixtures]("multipleParameterLists")

  def byNameParameter(value: => Int): String = MacroAdapters.forward[MacroAdaptersFixtures]("byNameParameter")

  def ctor1[F[_]]: Data = MacroAdapters.forward[MacroAdaptersFixtures]("ctor1")

  def ctor2[F[_, _]]: Data = MacroAdapters.forward[MacroAdaptersFixtures]("ctor2")

  def ctorK1[Alg[_[_]]]: Data = MacroAdapters.forward[MacroAdaptersFixtures]("ctorK1")

  def mixedKinds[F[_], A, G[_, _]]: Data = MacroAdapters.forward[MacroAdaptersFixtures]("mixedKinds")

  def resultSubtype[A](prefix: String): AdapterShow[A] = MacroAdapters.forward[MacroAdaptersFixtures]("resultSubtype")

  def overloaded(value: Int): String = MacroAdapters.forward[MacroAdaptersFixtures]("overloadedInt")

  def overloaded(value: String): String = MacroAdapters.forward[MacroAdaptersFixtures]("overloadedString")

  def phantomTypeParameter[A]: Data = MacroAdapters.forward[MacroAdaptersFixtures]("phantomTypeParameter")

  def notGenerated: String = "methods without MacroAdapters.forward are left alone"

  def sumValues(label: String, values: Int*): String = MacroAdapters.forward[MacroAdaptersFixtures]("sumValues")

  def explicitCall[A, B](a: A, b: B, @unused ignored: Int): String =
    MacroAdapters.forward[MacroAdaptersFixtures]("swapped[B, A](b, a)")

  def explicitLists(a: Int, b: String): String = MacroAdapters.forward[MacroAdaptersFixtures]("curried(a)(b)")

  def explicitTypesOnly[A, B]: Data = MacroAdapters.forward[MacroAdaptersFixtures]("phantomTypeParameter[B]")

  def factoryResult[R](factory: () => R): String =
    MacroAdapters.forward[MacroAdaptersFixtures]("factoryResult[R](factory)")

  def factoryResult[A, R](factory: A => R): String =
    MacroAdapters.forward[MacroAdaptersFixtures]("factoryResult[R](factory)")

  implicit class AdapterReceiverOps[A](private val value: A) {

    def describeReceiver(label: String): String = MacroAdapters.forward[MacroAdaptersFixtures]("describeReceiver")

    def labelFirst[L](label: L): String = MacroAdapters.forward[MacroAdaptersFixtures]("swapped[L, A](label, value)")
  }

  implicit class AdapterListOps[A](private val list: List[A]) extends AnyVal {

    def describeList: String = MacroAdapters.forward[MacroAdaptersFixtures]("describeList")
  }

  implicit class AdapterInterpolator(private val context: StringContext) {

    def adapt(args: Any*): String = MacroAdapters.forward[MacroAdaptersFixtures]("interpolate")
  }
}

// Variant, to check that the class's type parameters can become the implementation's.
@MacroAdapters
final class MacroAdaptersGenericHolder[+A] {

  def withOwn[B, C]: Data = MacroAdapters.forward[MacroAdaptersFixtures]("typeParameters")
}

// A bundle that can only be created with a whitebox context.
final private class MacroAdaptersWhiteboxFixtures(val c: whitebox.Context)
    extends MacroCommonsScala2
    with MacroAdaptersFixturesImpl

// The blackbox entry points of an object whose other entry points are whitebox.
@MacroAdapters
trait MacroAdaptersBlackboxPart {

  def blackboxResult: Any = MacroAdapters.forward[MacroAdaptersFixtures]("noParameters")
}

@MacroAdapters(MacroAdapters.Whitebox)
object MacroAdaptersWhiteboxFixtures extends MacroAdaptersBlackboxPart {

  def whiteboxResult[A, B, C]: Any = MacroAdapters.forward[MacroAdaptersWhiteboxFixtures]("typeParameters")
}

@MacroAdapters
trait MacroAdaptersCompanionCompat {

  implicit def derived[A]: AdapterShow[A] = MacroAdapters.forward[MacroAdaptersFixtures]("derivedShow")
}

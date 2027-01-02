package hearth
package cq

import dotty.tools.dotc.ast.tpd
import dotty.tools.dotc.core.Contexts.*
import dotty.tools.dotc.core.Names.Name
import dotty.tools.dotc.core.ParamInfo
import dotty.tools.dotc.core.Symbols.*
import dotty.tools.dotc.core.Types.*
import dotty.tools.dotc.typer.Typer
import dotty.tools.dotc.util.Spans.Span
import java.lang.reflect.{InvocationTargetException, Method}

/** The compiler helpers that the typed phase of the Scala 3 Cross-Quotes plugin needs beyond tree and type
  * constructors.
  *
  * The plugin is compiled once, against the oldest supported compiler, and runs inside every newer one, so it can only
  * link to methods that all of them have with the same JVM signature. The compiler's own helpers do not keep theirs:
  * Scala 3.11 turned the implicit classes `tpd.TreeOps` and `TypeApplications` into extension methods
  * ([[https://github.com/scala/scala3/pull/27692 scala/scala3#27692]]). So tree helpers are rebuilt here from
  * `tpd.Apply`/`tpd.TypeApply`/`tpd.Select`/`tpd.TypeTree` and tree traversers, and the type helpers whose semantics
  * differ between compilers (e.g. how `appliedTo` reduces type lambdas) are looked up in the running compiler, in the
  * shape it has. `scripts/check-cross-quotes-plugin-linkage.scala` checks the plugin's references against a compiler.
  */
private[cq] object CompilerApi {

  // ---------------------------------------------------------------------------------------------------------------
  // Trees
  // ---------------------------------------------------------------------------------------------------------------

  extension (tree: tpd.Tree) {

    /** `tree.name`, with the denotation of the member computed from the type of `tree`. */
    def selectName(name: Name)(using Context): tpd.Tree = tpd.Select(tree, name)

    /** `tree.name` referring to the given member type. */
    def selectType(tp: NamedType)(using Context): tpd.Tree = tpd.Select(tree, tp)

    /** `tree(args...)` */
    def applyTo(args: tpd.Tree*)(using Context): tpd.Tree = tpd.Apply(tree, args.toList)

    /** `tree[targs...]`, or `tree` without type arguments. */
    def applyToTypes(targs: Type*)(using Context): tpd.Tree =
      if targs.isEmpty then tree else tpd.TypeApply(tree, targs.toList.map(tpd.TypeTree(_, false)))

    /** `tree.asInstanceOf[tp]`, assuming that it cannot fail (as the compiler's own casts of trees). */
    def castTo(tp: Type)(using Context): tpd.Tree = {
      assert(tp.isValueType, s"bad cast: ${tree.show}.asInstanceOf[${tp.show}]")
      val cast = if ctx.erasedTypes then defn.Any_asInstanceOf else defn.Any_typeCast
      tpd.TypeApply(
        tpd.Select(tree, TermRef(tree.tpe, cast.name.asTermName, cast.denot.asSeenFrom(tree.tpe))),
        List(tpd.TypeTree(tp, false))
      )
    }

    def hasSubTree(p: tpd.Tree => Boolean)(using Context): Boolean = {
      val accumulator = new tpd.TreeAccumulator[Boolean] {
        def apply(found: Boolean, subTree: tpd.Tree)(using Context): Boolean =
          found || p(subTree) || foldOver(found, subTree)
      }
      accumulator(false, tree)
    }

    def subTreesWhere(p: tpd.Tree => Boolean)(using Context): List[tpd.Tree] = {
      val found = List.newBuilder[tpd.Tree]
      val traverser = new tpd.TreeTraverser {
        def traverse(subTree: tpd.Tree)(using Context): Unit = {
          if p(subTree) then found += subTree
          traverseChildren(subTree)
        }
      }
      traverser.traverse(tree)
      found.result()
    }
  }

  // ---------------------------------------------------------------------------------------------------------------
  // Types
  // ---------------------------------------------------------------------------------------------------------------

  extension (tpe: Type) {

    /** `tpe[arg]`, reduced as the running compiler reduces type applications. */
    def typeApplied(arg: Type)(using Context): Type =
      TypeApplicationsApi.appliedTo.invoke(tpe, arg, ctx).asInstanceOf[Type]

    /** The type parameters of a type constructor, empty for a proper type. */
    def typeParameters(using Context): List[ParamInfo] =
      TypeApplicationsApi.typeParams.invoke(tpe, ctx).asInstanceOf[List[ParamInfo]]

    /** The type arguments of an applied type, empty for other types. */
    def typeArguments(using Context): List[Type] =
      TypeApplicationsApi.argInfos.invoke(tpe, ctx).asInstanceOf[List[Type]]
  }

  // ---------------------------------------------------------------------------------------------------------------
  // Typer
  // ---------------------------------------------------------------------------------------------------------------

  /** `Typer.inferImplicitArg`: Scala 3.9 added an `ignored: Set[Symbol]` parameter to it. */
  def inferImplicitArg(formal: Type, span: Span, ignored: Set[Symbol])(using ctx: Context): tpd.Tree = {
    val method = inferImplicitArgMethod
    val args: Seq[AnyRef] =
      if method.getParameterCount == 4 then Seq(formal, java.lang.Long.valueOf(span.coords), ignored, ctx)
      else Seq(formal, java.lang.Long.valueOf(span.coords), ctx)
    invoke(method, ctx.typer, args*).asInstanceOf[tpd.Tree]
  }

  private lazy val inferImplicitArgMethod: Method =
    classOf[Typer].getMethods.find(_.getName == "inferImplicitArg").getOrElse {
      throw unsupportedCompiler("Typer.inferImplicitArg")
    }

  // ---------------------------------------------------------------------------------------------------------------
  // Feature discovery
  // ---------------------------------------------------------------------------------------------------------------

  /** A helper method on `Type` that compilers define as an extension method of some object (the type is its first
    * parameter). Candidates are `(object class, method name)` pairs, in the order they are tried; the first one found
    * is used for the rest of the compilation.
    */
  final private class ExtensionMethod(description: String, candidates: List[(String, String)], parameters: Class[?]*) {
    private lazy val resolved: (AnyRef, Method) = {
      val loader = classOf[Type].getClassLoader
      candidates.iterator
        .flatMap { case (objectClassName, methodName) =>
          try {
            val objectClass = Class.forName(objectClassName, true, loader)
            val instance = objectClass.getField("MODULE$").get(null)
            Some(instance -> objectClass.getMethod(methodName, parameters*))
          } catch {
            case _: ClassNotFoundException | _: NoSuchFieldException | _: NoSuchMethodException => None
          }
        }
        .nextOption()
        .getOrElse(throw unsupportedCompiler(description))
    }

    def invoke(args: AnyRef*): AnyRef = CompilerApi.invoke(resolved._2, resolved._1, args*)
  }

  private object TypeApplicationsApi {
    private val context = classOf[Context]
    private val tpe = classOf[Type]

    // Up to Scala 3.10 the methods of the value class `TypeApplications`, since 3.11 extension methods in `Types`.
    private def candidates(name: String): List[(String, String)] = List(
      "dotty.tools.dotc.core.TypeApplications$" -> s"$name$$extension",
      "dotty.tools.dotc.core.Types$" -> name
    )

    val appliedTo = new ExtensionMethod("Type#appliedTo(Type)", candidates("appliedTo"), tpe, tpe, context)
    val typeParams = new ExtensionMethod("Type#typeParams", candidates("typeParams"), tpe, context)
    val argInfos = new ExtensionMethod("Type#argInfos", candidates("argInfos"), tpe, context)
  }

  // The compiler signals errors such as cyclic references with exceptions, which have to reach it unwrapped.
  private def invoke(method: Method, receiver: AnyRef, args: AnyRef*): AnyRef =
    try method.invoke(receiver, args*)
    catch { case e: InvocationTargetException if e.getCause != null => throw e.getCause }

  private def unsupportedCompiler(missing: String): Throwable = {
    val compilerVersion =
      try {
        val properties = Class.forName("dotty.tools.dotc.config.Properties$", true, classOf[Type].getClassLoader)
        properties.getMethod("versionNumberString").invoke(properties.getField("MODULE$").get(null)).toString
      } catch { case _: Throwable => "(unknown version)" }
    new UnsupportedOperationException(
      s"Hearth Cross-Quotes compiler plugin does not support Scala $compilerVersion: it has no $missing that the plugin knows how to call. Please report it at https://github.com/kubuszok/hearth/issues"
    )
  }
}

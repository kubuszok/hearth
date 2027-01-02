package hearth
package typed

import java.lang.reflect.{Method, Modifier}

/** Reflective method invocation used by `Expr.semiEval`, following the access rules of Java rather than forcing access.
  *
  * A method found on the runtime class of a value is often declared by a class that the caller cannot access, e.g.
  * `size()` of `java.util.ImmutableCollections$List12` (what `java.util.List.of(a, b)` returns). Making it accessible
  * with `setAccessible` fails on JDK 16+ (the `java.base` module does not open `java.util`) and prints an "illegal
  * reflective access" warning on JDK 9-15, while Java code calls the same method through the public type that declares
  * it (`java.util.List.size()`) - virtual dispatch still runs the runtime class's implementation.
  */
private[hearth] object ReflectiveInvocation {

  /** Invokes `method` on `receiver` (`null` for a static method) through a declaration that can be accessed. */
  def invoke(method: Method, receiver: Any, args: Seq[Any]): Any = {
    val target =
      if (isAccessible(method) || receiver == null) method
      else accessibleDeclarationOf(method, receiver.getClass).getOrElse(method)
    // Private and package-private members of classes in the unnamed module (user code) can still be opened. When they
    // cannot, `invoke` reports the `IllegalAccessException`.
    if (!isAccessible(target)) target.trySetAccessible(): Unit
    target.invoke(receiver, args.map(_.asInstanceOf[AnyRef])*)
  }

  /** Whether `method` can be invoked without `setAccessible`: public, declared in a public class of a package that its
    * module exports.
    */
  def isAccessible(method: Method): Boolean = {
    val owner = method.getDeclaringClass
    Modifier.isPublic(method.getModifiers) && Modifier.isPublic(owner.getModifiers) &&
    owner.getModule.isExported(owner.getPackageName)
  }

  /** The same method (same name and parameter types) declared by an accessible supertype of `receiverClass`. */
  def accessibleDeclarationOf(method: Method, receiverClass: Class[?]): Option[Method] = {
    val parameterTypes = method.getParameterTypes
    supertypesOf(receiverClass).iterator
      .flatMap { supertype =>
        try Some(supertype.getDeclaredMethod(method.getName, parameterTypes*))
        catch { case _: NoSuchMethodException => None }
      }
      .find(candidate => isAccessible(candidate) && !Modifier.isStatic(candidate.getModifiers))
  }

  /** Arguments of a call to the Java varargs `method`, with the variable ones packed into an array of the parameter's
    * component type. `None` when `args` do not fit `method`.
    *
    * @param spreadLast
    *   whether the variable arguments are given as the single last argument (a Scala collection or an array), as with
    *   `xs: _*` or the arguments that Scala 3 wraps into a sequence, rather than one by one
    */
  def javaVarargsArguments(method: Method, args: List[Any], spreadLast: Boolean): Option[List[Any]] = {
    val parameterTypes = method.getParameterTypes.toList
    val fixedCount = parameterTypes.size - 1
    val (fixed, variable) = args.splitAt(fixedCount)
    val elements = (spreadLast, variable) match {
      case (false, _)                                                     => Some(variable)
      case (true, List(collection: Iterable[?]))                          => Some(collection.toList)
      case (true, List(array)) if array != null && array.getClass.isArray =>
        Some(List.tabulate(java.lang.reflect.Array.getLength(array))(java.lang.reflect.Array.get(array, _)))
      case _ => None
    }
    elements
      .filter(_ => method.isVarArgs && fixed.sizeCompare(fixedCount) == 0 && accepts(parameterTypes, fixed))
      .flatMap { elements =>
        try {
          val array = java.lang.reflect.Array.newInstance(parameterTypes.last.getComponentType, elements.size)
          elements.zipWithIndex.foreach { case (element, index) => java.lang.reflect.Array.set(array, index, element) }
          Some(fixed :+ array)
        } catch { case _: IllegalArgumentException | _: NullPointerException => None }
      }
  }

  private def accepts(parameterTypes: List[Class[?]], args: List[Any]): Boolean =
    parameterTypes.zip(args).forall { case (parameterType, arg) =>
      if (arg == null) !parameterType.isPrimitive else boxed(parameterType).isInstance(arg)
    }

  private def boxed(cls: Class[?]): Class[?] =
    if (!cls.isPrimitive) cls
    else java.lang.reflect.Array.get(java.lang.reflect.Array.newInstance(cls, 1), 0).getClass

  /** `cls`, its superclasses and all the interfaces they implement, the closest ones first. */
  private def supertypesOf(cls: Class[?]): List[Class[?]] = {
    @scala.annotation.tailrec
    def loop(queue: List[Class[?]], seen: Vector[Class[?]]): Vector[Class[?]] = queue match {
      case Nil                                 => seen
      case head :: tail if seen.contains(head) => loop(tail, seen)
      case head :: tail                        =>
        val direct = Option(head.getSuperclass).toList ++ head.getInterfaces.toList
        loop(tail ++ direct, seen :+ head)
    }
    loop(List(cls), Vector.empty).toList
  }
}

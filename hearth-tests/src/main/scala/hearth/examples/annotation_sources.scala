package hearth
package examples
package annotationsources

final class First extends scala.annotation.StaticAnnotation
final class Second extends scala.annotation.StaticAnnotation
final class Third extends scala.annotation.StaticAnnotation

@First @Second @Third
final class InDeclarationOrder(@Third @First val a: Int) {
  @Second @First def method(@Third @Second b: Int): Int = a + b
}

final case class WithTransientField(@transient a: Int, @First b: String)

trait Animal {
  @First @Second def name: String
  def describe(@Third loud: Boolean): String
}

final case class Dog(name: String) extends Animal {
  override def describe(loud: Boolean): String = if (loud) name.toUpperCase else name
}

final case class WithMetaAnnotations(
    @(First @scala.annotation.meta.field) a: Int,
    @(Second @scala.annotation.meta.getter) b: Int,
    @(Third @scala.annotation.meta.param @scala.annotation.meta.field) c: Int
)

package hearth
package examples
package typeintrospection

enum JvmColor extends java.lang.Enum[JvmColor] {
  case Red, Green
}

enum ScalaColor {
  case Red, Green
}

object Ids {
  opaque type UserId = String
}

opaque type TopLevelId = String

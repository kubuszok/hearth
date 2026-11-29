package hearth
package examples
package wiring

final case class WiredX()
final case class WiredA(x: WiredX)
final case class WiredB(a: WiredA)
final case class WiredC(a: WiredA, b: WiredB)

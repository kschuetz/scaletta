package software.kes.scaletta.api

object RuntimeContextId {
  def apply[A](value: Int): RuntimeContextId[A] = new RuntimeContextId(value)
}

final class RuntimeContextId[+A](val value: Int) extends AnyVal {
  override def toString = s"RuntimeContextId($value)"
}

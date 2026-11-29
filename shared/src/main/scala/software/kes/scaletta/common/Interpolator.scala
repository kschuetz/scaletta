package software.kes.scaletta.common

sealed trait Interpolator {
  def name: String
}

object Interpolator {

  def fromName(name: String): Interpolator = name match {
    case S.name => S
    case Raw.name => Raw
    case F.name => F
    case _ => Custom(name)
  }

  /**
   * The "raw", "f", and "s" interpolators are built-in.
   */

  case object S extends Interpolator {
    final val name: String = "s"
  }

  case object Raw extends Interpolator {
    final val name: String = "raw"
  }

  case object F extends Interpolator {
    final val name: String = "f"
  }

  case class Custom(name: String) extends Interpolator

}

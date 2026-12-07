package software.kes.scaletta.internal.builtins

import software.kes.scaletta.api.Type

sealed trait ResolutionError

object ResolutionError {
  case object Ambiguous extends ResolutionError

  case object NotFound extends ResolutionError

  final case class UnresolvedTypeParameter(variable: Type.Variable) extends ResolutionError
}

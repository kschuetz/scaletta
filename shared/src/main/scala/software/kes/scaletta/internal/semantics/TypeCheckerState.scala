package software.kes.scaletta.internal.semantics

import software.kes.scaletta.api.RuntimeContextId
import software.kes.scaletta.internal.reporting.Pos

private[semantics] object TypeCheckerState {
  val empty: TypeCheckerState = TypeCheckerState(Vector.empty, Set.empty)
}

final case class TypeCheckerState private[semantics](errors: Vector[Pos[SemanticError]],
                                                     requiredContexts: Set[RuntimeContextId]) {
  def addError(err: Pos[SemanticError]): TypeCheckerState =
    copy(errors = errors :+ err)

  def addErrors(errs: Vector[Pos[SemanticError]]): TypeCheckerState =
    copy(errors = errors ++ errs)

  def addContexts(contexts: Set[RuntimeContextId]): TypeCheckerState =
    copy(requiredContexts = requiredContexts ++ contexts)
}

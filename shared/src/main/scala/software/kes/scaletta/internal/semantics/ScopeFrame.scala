package software.kes.scaletta.internal.semantics

object ScopeFrame {
  val empty: ScopeFrame = ScopeFrame(Vector.empty, Set.empty, Set.empty)
}

/** Keeps sentinel sets on the same layer as bindings so declaring a name lifts forward-ref and self-ref restrictions. */
final case class ScopeFrame(bindings: Vector[UnifiedScopeBinding],
                            futureInBlock: Set[String],
                            disallowedSelfRefs: Set[String]) {

  def slotCount: Int = bindings.length

  def addBinding(binding: UnifiedScopeBinding): ScopeFrame =
    copy(
      bindings = bindings :+ binding,
      futureInBlock = futureInBlock - binding.name,
      disallowedSelfRefs = disallowedSelfRefs - binding.name
    )

  def addBindings(newBindings: Vector[UnifiedScopeBinding]): ScopeFrame = {
    val boundNames = newBindings.foldLeft(Set.empty[String]) { (acc, b) =>
      acc + b.name
    }
    copy(
      bindings = bindings ++ newBindings,
      futureInBlock = futureInBlock -- boundNames,
      disallowedSelfRefs = disallowedSelfRefs -- boundNames
    )
  }

  def findBinding(name: String): Option[UnifiedScopeBinding] =
    bindings.foldLeft(Option.empty[UnifiedScopeBinding]) { (acc, b) =>
      acc match {
        case Some(_) => acc
        case None =>
          if (b.name == name) {
            Some(b)
          } else {
            None
          }
      }
    }
}

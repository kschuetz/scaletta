package software.kes.scaletta.internal.semantics

import software.kes.scaletta.api.{ProperType, TypeId}

import scala.annotation.tailrec

object UnifiedScope {
  val empty: UnifiedScope = UnifiedScope(Nil)
}

/** Innermost frame is at the head so relative lookup depth is the walk distance, matching existing Linker coordinates. */
final case class UnifiedScope(frames: List[ScopeFrame]) {

  def depth: Int = frames.length

  def pushFrame(frame: ScopeFrame = ScopeFrame.empty): UnifiedScope =
    UnifiedScope(frame :: frames)

  def popFrame: (Option[ScopeFrame], UnifiedScope) =
    frames match {
      case Nil => (None, this)
      case head :: tail => (Some(head), UnifiedScope(tail))
    }

  def modifyCurrentFrame(f: ScopeFrame => ScopeFrame): UnifiedScope =
    frames match {
      case Nil => UnifiedScope(f(ScopeFrame.empty) :: Nil)
      case head :: tail => UnifiedScope(f(head) :: tail)
    }

  def bind(name: String,
           kind: LocalBindingKind,
           tpe: Option[ProperType[TypeId]] = None): (UnifiedScopeBinding, UnifiedScope) = {
    val currentFrame = frames.headOption.getOrElse(ScopeFrame.empty)
    val nextSlot = currentFrame.slotCount
    val binding = UnifiedScopeBinding(name, nextSlot, kind, tpe)
    val updatedFrame = currentFrame.addBinding(binding)
    val updatedScope = frames match {
      case Nil => UnifiedScope(updatedFrame :: Nil)
      case _ :: tail => UnifiedScope(updatedFrame :: tail)
    }
    (binding, updatedScope)
  }

  def lookup(name: String): Option[(Int, UnifiedScopeBinding)] = {
    @tailrec
    def go(remaining: List[ScopeFrame], currentDepth: Int): Option[(Int, UnifiedScopeBinding)] =
      remaining match {
        case Nil => None
        case frame :: rest =>
          frame.findBinding(name) match {
            case Some(binding) => Some((currentDepth, binding))
            case None => go(rest, currentDepth + 1)
          }
      }

    go(frames, 0)
  }

  def isFutureInBlock(name: String): Boolean = {
    @tailrec
    def go(remaining: List[ScopeFrame]): Boolean =
      remaining match {
        case Nil => false
        case frame :: rest =>
          if (frame.futureInBlock.contains(name)) {
            true
          } else if (frame.findBinding(name).isDefined) {
            false
          } else {
            go(rest)
          }
      }

    go(frames)
  }

  def isDisallowedSelfRef(name: String): Boolean = {
    @tailrec
    def go(remaining: List[ScopeFrame]): Boolean =
      remaining match {
        case Nil => false
        case frame :: rest =>
          if (frame.disallowedSelfRefs.contains(name)) {
            true
          } else if (frame.findBinding(name).isDefined) {
            false
          } else {
            go(rest)
          }
      }

    go(frames)
  }
}

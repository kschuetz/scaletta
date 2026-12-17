package software.kes.scaletta.api

object RuntimeContexts {
  def empty: RuntimeContexts = new RuntimeContexts(Map.empty)

  def combine(contexts: RuntimeContexts*): RuntimeContexts =
    contexts.foldLeft(empty)(_ overrideWith _)
}

final class RuntimeContexts private(private val contexts: Map[RuntimeContextId[Any], Any])
  extends RuntimeContextReader {

  def readRuntimeContext[A](id: RuntimeContextId[A]): A =
    contexts.get(id) match {
      case Some(value) => value.asInstanceOf[A]
      case None => throw new NoSuchElementException(s"Context $id not found")
    }

  def add[A](id: RuntimeContextId[A], value: A): RuntimeContexts =
    new RuntimeContexts(contexts + (id -> value))

  def remove[A](id: RuntimeContextId[A]): RuntimeContexts =
    new RuntimeContexts(contexts - id)

  def overrideWith(other: RuntimeContexts): RuntimeContexts =
    new RuntimeContexts(contexts ++ other.contexts)

  override def equals(other: Any): Boolean = other match {
    case that: RuntimeContexts =>
      contexts == that.contexts
    case _ => false
  }

  override def hashCode(): Int = contexts.hashCode()

  override def toString(): String = s"RuntimeContexts($contexts)"
}

package software.kes.scaletta.api

trait RuntimeContextRegistry {
  def createRuntimeContextType[A](): RuntimeContextId[A]
}

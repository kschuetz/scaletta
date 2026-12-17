package software.kes.scaletta.api

trait RuntimeContextReader {
  def readRuntimeContext[A](id: RuntimeContextId[A]): A
}

package software.kes.scaletta.testsupport

import software.kes.scaletta.api.{RuntimeContextId, RuntimeContextReader}

object emptyContextReader extends RuntimeContextReader {
  def readRuntimeContext[A](id: RuntimeContextId[A]): A =
    throw new NoSuchElementException("No contexts")
}

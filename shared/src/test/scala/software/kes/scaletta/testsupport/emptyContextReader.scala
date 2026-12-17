package software.kes.scaletta.testsupport

import software.kes.scaletta.api.{Environment, RuntimeContextId, RuntimeContextReader}

object emptyContextReader extends RuntimeContextReader {
  def readRuntimeContext[A](id: RuntimeContextId[A]): A =
    throw new NoSuchElementException("No contexts")

  implicit def toEnvironment(reader: emptyContextReader.type): Environment = Environment.empty
}

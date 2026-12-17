package software.kes.scaletta.testsupport

import software.kes.scaletta.api.Environment

object emptyEnvironment {
  implicit def toEnvironment(e: emptyEnvironment.type): Environment = Environment.empty
}

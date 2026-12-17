package software.kes.scaletta.api

object Environment {
  val default: Environment = Environment()
}

case class Environment(runtimeContexts: RuntimeContexts = RuntimeContexts.empty,
                       platformServices: PlatformServices = PlatformServices.default)

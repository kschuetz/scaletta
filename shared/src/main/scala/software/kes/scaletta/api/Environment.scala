package software.kes.scaletta.api

object Environment {
  val default: Environment = Environment()
  val empty: Environment = default
}

case class Environment(runtimeContexts: RuntimeContextReader = RuntimeContexts.empty,
                       platformServices: PlatformServices = PlatformServices.default)

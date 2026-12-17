package software.kes.scaletta.api

object PlatformServices {
  val default = PlatformServices(Console.nullConsole)
}

case class PlatformServices(console: Console)

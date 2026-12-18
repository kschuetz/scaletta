package software.kes.scaletta.api

import software.kes.scaletta.services.DefaultRandom

object PlatformServices {
  val default = PlatformServices(Console.nullConsole, DefaultRandom.create())
}

case class PlatformServices(console: Console,
                            random: Random)

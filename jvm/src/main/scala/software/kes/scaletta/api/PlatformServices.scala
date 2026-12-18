package software.kes.scaletta.api

import software.kes.scaletta.services.DefaultRandom

import java.time.Clock

object PlatformServices {
  val default = PlatformServices(Console.nullConsole, DefaultRandom.create(), Clock.systemUTC)
}

case class PlatformServices(console: Console,
                            random: Random,
                            clock: Clock)

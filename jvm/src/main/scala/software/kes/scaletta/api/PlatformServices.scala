package software.kes.scaletta.api

import java.time.Clock
import scala.util.Random

object PlatformServices {
  val default = PlatformServices(Console.nullConsole, new Random, Clock.systemUTC)
}

case class PlatformServices(console: Console,
                            random: Random,
                            clock: Clock)

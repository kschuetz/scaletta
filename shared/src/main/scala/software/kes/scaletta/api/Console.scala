package software.kes.scaletta.api

trait Console {
  def print(s: Any): Unit

  def println(s: Any): Unit
}

object Console {
  object nullConsole extends Console {
    def print(s: Any): Unit = ()

    def println(s: Any): Unit = ()
  }
}

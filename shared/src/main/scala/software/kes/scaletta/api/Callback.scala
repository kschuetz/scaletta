package software.kes.scaletta.api

trait CallTarget

trait Callback extends CallTarget {
  def setArgument(index: Int, value: Any): Unit
}

trait Thunk extends CallTarget

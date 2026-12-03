package software.kes.scaletta.internal.interpreter

import software.kes.scaletta.api.Thunk

/**
 * A runtime representation of a thunk, combining a user function index and a captured frame.
 */
private[interpreter] object RuntimeThunk {
  def apply(functionIndex: Int, capturedFrame: CapturedFrame): RuntimeThunk =
    new RuntimeThunk(functionIndex, capturedFrame)
}

private[interpreter] final class RuntimeThunk(val functionIndex: Int,
                                              val capturedFrame: CapturedFrame) extends Thunk

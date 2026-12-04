package software.kes.scaletta.internal.library.standard

import software.kes.scaletta.api.{ArgumentReader, NativeStep}

object LogicalOps {
  def and(args: ArgumentReader): NativeStep =
    if (args.readBoolean(0)) {
      NativeStep.call(args.unsafeReadThunk(1), returnBoolean)
    } else returnFalse

  def or(args: ArgumentReader): NativeStep =
    if (args.readBoolean(0)) returnTrue
    else {
      NativeStep.call(args.unsafeReadThunk(1), returnBoolean)
    }

  def not(args: ArgumentReader): Boolean =
    !args.readBoolean(0)

  private def returnBoolean(value: Any): NativeStep =
    returnBoolean(value.asInstanceOf[Boolean])

  private def returnBoolean(value: Boolean): NativeStep =
    if (value) returnTrue else returnFalse

  private val returnFalse = NativeStep.done(false)

  private val returnTrue = NativeStep.done(true)
}

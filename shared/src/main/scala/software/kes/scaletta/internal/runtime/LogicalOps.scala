package software.kes.scaletta.internal.runtime

import software.kes.scaletta.api.ArgumentReader

object LogicalOps {
  def and(args: ArgumentReader): Boolean =
    args.readBoolean(0) &&
      args.readBoolean(1) // TODO: read thunk

  def or(args: ArgumentReader): Boolean =
    args.readBoolean(0) ||
      args.readBoolean(1) // TODO: read thunk

  def not(args: ArgumentReader): Boolean =
    !args.readBoolean(0)
}

package software.kes.scaletta.internal.intrinsic

sealed trait IntrinsicFunction

object IntrinsicFunction {
  case object LogicalAnd extends IntrinsicFunction

  case object LogicalOr extends IntrinsicFunction

  case object LogicalNot extends IntrinsicFunction
}

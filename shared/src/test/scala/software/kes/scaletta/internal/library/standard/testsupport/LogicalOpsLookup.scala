package software.kes.scaletta.internal.library.standard.testsupport

import software.kes.scaletta.api.{Name, NativeFunctionId}
import software.kes.scaletta.internal.builtins.MethodResolver
import software.kes.scaletta.internal.runtime.CoreTypes
import software.kes.scaletta.internal.symbols.SignatureQuery

final class LogicalOpsLookup(methodResolver: MethodResolver) {
  val and: NativeFunctionId =
    methodResolver.resolveBestMethod(CoreTypes.BooleanT, Name("&&"), SignatureQuery.of(CoreTypes.BooleanT))
      .getOrElse(throw new AssertionError("Could not resolve method && for Boolean"))
      .nativeFunctionId

  val or: NativeFunctionId =
    methodResolver.resolveBestMethod(CoreTypes.BooleanT, Name("||"), SignatureQuery.of(CoreTypes.BooleanT))
      .getOrElse(throw new AssertionError("Could not resolve method || for Boolean"))
      .nativeFunctionId

  val not: NativeFunctionId =
    methodResolver.resolveBestMethod(CoreTypes.BooleanT, Name("!"), SignatureQuery.empty)
      .getOrElse(throw new AssertionError("Could not resolve method ! for Boolean"))
      .nativeFunctionId
}

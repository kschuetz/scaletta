package software.kes.scaletta.internal.library.standard.testsupport

import software.kes.scaletta.api.{Name, NativeFunctionId}
import software.kes.scaletta.internal.builtins.MethodResolver
import software.kes.scaletta.internal.runtime.CoreTypes
import software.kes.scaletta.internal.symbols.SignatureQuery

final class StringsLookup(methodResolver: MethodResolver) {
  private val typ = CoreTypes.StringT

  val length: NativeFunctionId = resolve("length", SignatureQuery.empty)
  val size: NativeFunctionId = resolve("size", SignatureQuery.empty)
  val isEmpty: NativeFunctionId = resolve("isEmpty", SignatureQuery.empty)
  val nonEmpty: NativeFunctionId = resolve("nonEmpty", SignatureQuery.empty)
  val apply: NativeFunctionId = resolve("apply", SignatureQuery.of(CoreTypes.IntT))
  val charAt: NativeFunctionId = resolve("charAt", SignatureQuery.of(CoreTypes.IntT))

  object add {
    val string: NativeFunctionId = resolve("+", SignatureQuery.of(CoreTypes.StringT))
    val int: NativeFunctionId = resolve("+", SignatureQuery.of(CoreTypes.IntT))
    val long: NativeFunctionId = resolve("+", SignatureQuery.of(CoreTypes.LongT))
    val double: NativeFunctionId = resolve("+", SignatureQuery.of(CoreTypes.DoubleT))
    val float: NativeFunctionId = resolve("+", SignatureQuery.of(CoreTypes.FloatT))
    val boolean: NativeFunctionId = resolve("+", SignatureQuery.of(CoreTypes.BooleanT))
    val char: NativeFunctionId = resolve("+", SignatureQuery.of(CoreTypes.CharT))
    val short: NativeFunctionId = resolve("+", SignatureQuery.of(CoreTypes.ShortT))
    val byte: NativeFunctionId = resolve("+", SignatureQuery.of(CoreTypes.ByteT))
    val any: NativeFunctionId = resolve("+", SignatureQuery.of(CoreTypes.AnyT))
  }

  val substring: NativeFunctionId = resolve("substring", SignatureQuery.of(CoreTypes.IntT))
  val substring2: NativeFunctionId = resolve("substring", SignatureQuery.of(CoreTypes.IntT, CoreTypes.IntT))
  val slice: NativeFunctionId = resolve("slice", SignatureQuery.of(CoreTypes.IntT, CoreTypes.IntT))
  val take: NativeFunctionId = resolve("take", SignatureQuery.of(CoreTypes.IntT))
  val takeRight: NativeFunctionId = resolve("takeRight", SignatureQuery.of(CoreTypes.IntT))
  val drop: NativeFunctionId = resolve("drop", SignatureQuery.of(CoreTypes.IntT))
  val dropRight: NativeFunctionId = resolve("dropRight", SignatureQuery.of(CoreTypes.IntT))

  val containsString: NativeFunctionId = resolve("contains", SignatureQuery.of(CoreTypes.StringT))
  val containsChar: NativeFunctionId = resolve("contains", SignatureQuery.of(CoreTypes.CharT))

  val startsWith: NativeFunctionId = resolve("startsWith", SignatureQuery.of(CoreTypes.StringT))
  val startsWithOffset: NativeFunctionId = resolve("startsWith", SignatureQuery.of(CoreTypes.StringT, CoreTypes.IntT))
  val endsWith: NativeFunctionId = resolve("endsWith", SignatureQuery.of(CoreTypes.StringT))

  val indexOfString: NativeFunctionId = resolve("indexOf", SignatureQuery.of(CoreTypes.StringT))
  val indexOfStringFrom: NativeFunctionId = resolve("indexOf", SignatureQuery.of(CoreTypes.StringT, CoreTypes.IntT))
  val indexOfChar: NativeFunctionId = resolve("indexOf", SignatureQuery.of(CoreTypes.CharT))
  val indexOfCharFrom: NativeFunctionId = resolve("indexOf", SignatureQuery.of(CoreTypes.CharT, CoreTypes.IntT))

  val lastIndexOfString: NativeFunctionId = resolve("lastIndexOf", SignatureQuery.of(CoreTypes.StringT))
  val lastIndexOfStringFrom: NativeFunctionId = resolve("lastIndexOf", SignatureQuery.of(CoreTypes.StringT, CoreTypes.IntT))
  val lastIndexOfChar: NativeFunctionId = resolve("lastIndexOf", SignatureQuery.of(CoreTypes.CharT))
  val lastIndexOfCharFrom: NativeFunctionId = resolve("lastIndexOf", SignatureQuery.of(CoreTypes.CharT, CoreTypes.IntT))

  val toLowerCase: NativeFunctionId = resolve("toLowerCase", SignatureQuery.empty)
  val toUpperCase: NativeFunctionId = resolve("toUpperCase", SignatureQuery.empty)
  val trim: NativeFunctionId = resolve("trim", SignatureQuery.empty)

  val toIntOption: NativeFunctionId = resolve("toIntOption", SignatureQuery.empty)
  val toLongOption: NativeFunctionId = resolve("toLongOption", SignatureQuery.empty)
  val toDoubleOption: NativeFunctionId = resolve("toDoubleOption", SignatureQuery.empty)
  val toFloatOption: NativeFunctionId = resolve("toFloatOption", SignatureQuery.empty)
  val toBooleanOption: NativeFunctionId = resolve("toBooleanOption", SignatureQuery.empty)
  val toByteOption: NativeFunctionId = resolve("toByteOption", SignatureQuery.empty)
  val toShortOption: NativeFunctionId = resolve("toShortOption", SignatureQuery.empty)

  private def resolve(name: String, query: SignatureQuery): NativeFunctionId =
    methodResolver.resolveBestMethod(typ, Name(name), query) match {
      case Right(method) => method.nativeFunctionId
      case Left(err) => throw new AssertionError(s"Could not resolve method $name for String: $err")
    }
}

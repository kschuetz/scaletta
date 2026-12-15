package software.kes.scaletta.internal.library.standard.testsupport

import software.kes.scaletta.internal.builtins.MethodResolver

object StandardLibraryLookup {
  def create(methodResolver: MethodResolver): StandardLibraryLookup =
    new StandardLibraryLookup(new ArithmeticOpsLookup(methodResolver),
      new CollectionsLookup(methodResolver),
      new ComparisonOpsLookup(methodResolver),
      new DataTypesLookup(methodResolver),
      new EqualityOpsLookup(methodResolver),
      new LogicalOpsLookup(methodResolver),
      new MathLookup(methodResolver),
      new StringsLookup(methodResolver))
}

final class StandardLibraryLookup private(val arithmetic: ArithmeticOpsLookup,
                                          val collections: CollectionsLookup,
                                          val comparison: ComparisonOpsLookup,
                                          val dataTypes: DataTypesLookup,
                                          val equality: EqualityOpsLookup,
                                          val logical: LogicalOpsLookup,
                                          val math: MathLookup,
                                          val strings: StringsLookup)

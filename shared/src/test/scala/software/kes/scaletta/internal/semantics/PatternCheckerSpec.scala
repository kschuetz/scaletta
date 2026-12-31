package software.kes.scaletta.internal.semantics

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.internal.ScalettaFacade
import software.kes.scaletta.internal.ast.{LinkedInfo, LinkedPhase}
import software.kes.scaletta.internal.desugar.Desugarer
import software.kes.scaletta.internal.library.standard.StandardTypes
import software.kes.scaletta.internal.parser.Parser
import software.kes.scaletta.internal.reader.SourceReader
import software.kes.scaletta.internal.reporting.{CharIndex, LineMap, LineMapBuilder, Pos}
import software.kes.scaletta.internal.runtime.CoreTypes
import software.kes.scaletta.internal.scanner.{IdentifierPolicy, Scanner}
import software.kes.scaletta.internal.semantics.LocalBindingKind.PatternBinding
import software.kes.scaletta.internal.types.{AdjacencyTypeHierarchy, TypeResolutionError, TypeUniverse}
import software.kes.scaletta.util.NonEmptyVector

final class PatternCheckerSpec extends AnyFunSpec with Matchers {
  private val scaletta: ScalettaFacade = Scaletta.create().asInstanceOf[ScalettaFacade]
  private val checker: PatternChecker = PatternChecker.create(scaletta.universe.typeUniverse)
  private val zero: CharIndex = CharIndex(0)

  private def pos[A](value: A): Pos[A] = Pos(value, zero)

  private def local(name: String): Pos[LinkedPhase.Pattern[Pos]] =
    pos(LinkedPhase.Pattern.Identifier[Pos](pos(LinkedInfo.Local(0, 0, name, PatternBinding))))

  private def wildcard: Pos[LinkedPhase.Pattern[Pos]] =
    pos(LinkedPhase.Pattern.Wildcard[Pos]())

  private def literalInt(value: Int): Pos[LinkedPhase.Pattern[Pos]] =
    pos(LinkedPhase.Pattern.Literal[Pos](pos(LinkedPhase.Literal.IntLiteral[Pos](value))))

  private def literalBoolean(value: Boolean): Pos[LinkedPhase.Pattern[Pos]] = {
    val literal: LinkedPhase.Literal[Pos] = if (value) {
      LinkedPhase.Literal.True[Pos]()
    } else {
      LinkedPhase.Literal.False[Pos]()
    }
    pos(LinkedPhase.Pattern.Literal[Pos](pos(literal)))
  }

  private def literalString(value: String): Pos[LinkedPhase.Pattern[Pos]] =
    pos(LinkedPhase.Pattern.Literal[Pos](pos(LinkedPhase.Literal.StringLiteral[Pos](value))))

  private def literalUnit: Pos[LinkedPhase.Pattern[Pos]] =
    pos(LinkedPhase.Pattern.Literal[Pos](pos(LinkedPhase.Literal.UnitLiteral[Pos]())))

  private def literalNull: Pos[LinkedPhase.Pattern[Pos]] =
    pos(LinkedPhase.Pattern.Literal[Pos](pos(LinkedPhase.Literal.Null[Pos]())))

  private def tuple(elements: Pos[LinkedPhase.Pattern[Pos]]*): Pos[LinkedPhase.Pattern[Pos]] =
    pos(LinkedPhase.Pattern.Tuple[Pos](elements.toVector))

  private def product(name: String, args: Pos[LinkedPhase.Pattern[Pos]]*): Pos[LinkedPhase.Pattern[Pos]] =
    pos(LinkedPhase.Pattern.Product[Pos](pos(Left(TypeResolutionError.NotAProperType(name))), args.toVector))

  private def product(productType: ProperType[TypeId], args: Pos[LinkedPhase.Pattern[Pos]]*): Pos[LinkedPhase.Pattern[Pos]] =
    pos(LinkedPhase.Pattern.Product[Pos](pos(Right(productType)), args.toVector))

  private def typed(inner: Pos[LinkedPhase.Pattern[Pos]], target: ProperType[TypeId]): Pos[LinkedPhase.Pattern[Pos]] =
    pos(LinkedPhase.Pattern.Typed[Pos](inner, pos(Right(target))))

  private def clause(pattern: Pos[LinkedPhase.Pattern[Pos]],
                     guard: Option[Pos[LinkedPhase.Expression[Pos]]] = None): Pos[LinkedPhase.Case[Pos]] =
    pos(LinkedPhase.Case[Pos](pattern, guard, pos(LinkedPhase.Literal.UnitLiteral[Pos]())))

  private def clauseAt(pattern: Pos[LinkedPhase.Pattern[Pos]], begin: Int, end: Int): Pos[LinkedPhase.Case[Pos]] =
    Pos(LinkedPhase.Case[Pos](pattern, None, pos(LinkedPhase.Literal.UnitLiteral[Pos]())), CharIndex(begin), CharIndex(end))

  private def linkedCases(source: String): Vector[Pos[LinkedPhase.Case[Pos]]] = {
    val reader = SourceReader.create(source.iterator, LineMapBuilder.create(LineMap.create()))
    val scanner = Scanner.create(reader, IdentifierPolicy.Default)
    val parseResult = Parser.create().parse(scanner)
    withClue(s"Failed to parse: $source. ") {
      parseResult.diagnostics.hasErrors shouldBe false
    }
    val parsed = parseResult.value.getOrElse(fail(s"Failed to parse: $source"))
    val desugared = Desugarer.create().desugar(parsed.value)
    val linked = Linker.create(scaletta.universe, ImportScope.default).link(desugared)
    linked match {
      case LinkedPhase.Match(_, cases) => cases
      case other => fail(s"Expected a match expression, got $other")
    }
  }

  private def optionType(argument: ProperType[TypeId]): ProperType[TypeId] = {
    val optionName = Packages.scaletta.qualify(StandardTypes.names.OptionT)
    scaletta.universe.typeUniverse.nameIndex.get(optionName) match {
      case Some(constructor: Type.Constructor[TypeId]) => TypeApplier.fromNode(constructor).applyAll(argument)
      case other => fail(s"Expected Option type constructor, got $other")
    }
  }

  private final case class NestedSumFixture(universe: TypeUniverse,
                                            incompleteUniverse: TypeUniverse,
                                            cyclicUniverse: TypeUniverse,
                                            targetType: ProperType[TypeId],
                                            firstLeaf: ProperType[TypeId],
                                            secondLeaf: ProperType[TypeId],
                                            directLeaf: ProperType[TypeId])

  private def nestedSumFixture(): NestedSumFixture = {
    val root = Type.Constructor(TypeId(91001), NonEmptyVector(TypeParameter.covariant[TypeId]))
    val middle = Type.Constructor(TypeId(91002), NonEmptyVector(TypeParameter.covariant[TypeId]))
    val first = Type.Constructor(TypeId(91003), NonEmptyVector(TypeParameter.covariant[TypeId]))
    val second = Type.Constructor(TypeId(91004), NonEmptyVector(TypeParameter.covariant[TypeId]))
    val direct = Type.Constructor(TypeId(91005), NonEmptyVector(TypeParameter.covariant[TypeId]))
    val rootVariable = Type.variable(0)
    val middleTemplate = TypeApplier.fromNode(middle).applyAll(rootVariable)
    val firstTemplate = TypeApplier.fromNode(first).applyAll(rootVariable)
    val secondTemplate = TypeApplier.fromNode(second).applyAll(rootVariable)
    val directTemplate = TypeApplier.fromNode(direct).applyAll(rootVariable)
    val typeInfoMap = Map(
      root.name -> RuntimeTypeInfo.any.withPatternTypeInfo(
        PatternTypeInfo.Sum(Vector(middleTemplate, directTemplate), Vector("Branch(_)", "Direct(_)"))
      ),
      middle.name -> RuntimeTypeInfo.any.withPatternTypeInfo(
        PatternTypeInfo.Sum(Vector(firstTemplate, secondTemplate), Vector("First(_)", "Second(_)"))
      ),
      first.name -> RuntimeTypeInfo.any.withPatternTypeInfo(PatternTypeInfo.Product(Vector(rootVariable))),
      second.name -> RuntimeTypeInfo.any.withPatternTypeInfo(PatternTypeInfo.Product(Vector(rootVariable))),
      direct.name -> RuntimeTypeInfo.any.withPatternTypeInfo(PatternTypeInfo.Product(Vector(rootVariable)))
    )
    val supertypes: Map[Type[TypeId], Set[Type[TypeId]]] = Map(
      middle -> Set(root),
      first -> Set(middle),
      second -> Set(middle),
      direct -> Set(root)
    )
    val baseUniverse = scaletta.universe.typeUniverse
    val hierarchy = AdjacencyTypeHierarchy.fromMap(supertypes, Set.empty[Type.Nominal[TypeId]])

    def createUniverse(patternInfos: Map[TypeId, RuntimeTypeInfo]): TypeUniverse =
      new TypeUniverse(
        baseUniverse.nameIndex,
        hierarchy,
        baseUniverse.typeInfoMap ++ patternInfos,
        baseUniverse.staticSingletonInfoMap
      )

    val universe = createUniverse(typeInfoMap)
    val incompleteUniverse = createUniverse(typeInfoMap - second.name)
    val cyclicTypeInfoMap = typeInfoMap.updated(
      middle.name,
      RuntimeTypeInfo.any.withPatternTypeInfo(
        PatternTypeInfo.Sum(Vector(middleTemplate, secondTemplate), Vector("Loop(_)", "Second(_)"))
      )
    )
    NestedSumFixture(
      universe,
      incompleteUniverse,
      createUniverse(cyclicTypeInfoMap),
      TypeApplier.fromNode(root).applyAll(CoreTypes.BooleanT),
      TypeApplier.fromNode(first).applyAll(CoreTypes.BooleanT),
      TypeApplier.fromNode(second).applyAll(CoreTypes.BooleanT),
      TypeApplier.fromNode(direct).applyAll(CoreTypes.BooleanT)
    )
  }

  private def listType(argument: ProperType[TypeId]): ProperType[TypeId] = {
    val listName = Packages.scalettaCollection.qualify(StandardTypes.names.ListT)
    scaletta.universe.typeUniverse.nameIndex.get(listName) match {
      case Some(constructor: Type.Constructor[TypeId]) => TypeApplier.fromNode(constructor).applyAll(argument)
      case other => fail(s"Expected List type constructor, got $other")
    }
  }

  private def nonePattern: Pos[LinkedPhase.Pattern[Pos]] = {
    val noneName = Packages.scaletta.qualify(StandardTypes.names.NoneT)
    val noneType = scaletta.universe.typeUniverse.nameIndex.get(noneName) match {
      case Some(singleton: Type.Singleton[TypeId]) => singleton
      case other => fail(s"Expected None singleton type, got $other")
    }
    pos(LinkedPhase.Pattern.Product[Pos](pos(Right(noneType)), Vector.empty))
  }

  describe("PatternChecker") {
    describe("pattern typing") {
      it("propagates tuple element types and as-pattern bindings") {
        val tupleType = Type.tuple(CoreTypes.IntT, CoreTypes.StringT)
        val tuplePattern: Pos[LinkedPhase.Pattern[Pos]] =
          pos(LinkedPhase.Pattern.Tuple[Pos](Vector(local("left"), local("right"))))
        checker.typePattern(tuplePattern, tupleType) shouldBe Right(Map(
          "left" -> CoreTypes.IntT,
          "right" -> CoreTypes.StringT
        ))

        val asPattern: Pos[LinkedPhase.Pattern[Pos]] = pos(LinkedPhase.Pattern.As[Pos](
          pos(LinkedInfo.Local(0, 0, "whole", PatternBinding)),
          tuplePattern
        ))
        checker.typePattern(asPattern, tupleType) shouldBe Right(Map(
          "whole" -> tupleType,
          "left" -> CoreTypes.IntT,
          "right" -> CoreTypes.StringT
        ))
      }

      it("decomposes nested tuples and extracts variable bindings") {
        val innerLeft = Type.tuple(CoreTypes.IntT, CoreTypes.StringT)
        val innerRight = Type.tuple(CoreTypes.BooleanT, CoreTypes.LongT)
        val nestedTupleType = Type.tuple(innerLeft, innerRight)

        val nestedPattern: Pos[LinkedPhase.Pattern[Pos]] = pos(LinkedPhase.Pattern.Tuple[Pos](Vector(
          pos(LinkedPhase.Pattern.Tuple[Pos](Vector(local("a"), local("b")))),
          pos(LinkedPhase.Pattern.Tuple[Pos](Vector(local("c"), local("d"))))
        )))

        checker.typePattern(nestedPattern, nestedTupleType) shouldBe Right(Map(
          "a" -> CoreTypes.IntT,
          "b" -> CoreTypes.StringT,
          "c" -> CoreTypes.BooleanT,
          "d" -> CoreTypes.LongT
        ))
      }

      it("supports nested as-pattern bindings") {
        val tupleType = Type.tuple(CoreTypes.IntT, CoreTypes.StringT)
        val innerAs: Pos[LinkedPhase.Pattern[Pos]] = pos(LinkedPhase.Pattern.As[Pos](
          pos(LinkedInfo.Local(0, 0, "first", PatternBinding)),
          local("left")
        ))
        val asPattern: Pos[LinkedPhase.Pattern[Pos]] = pos(LinkedPhase.Pattern.As[Pos](
          pos(LinkedInfo.Local(0, 0, "whole", PatternBinding)),
          pos(LinkedPhase.Pattern.Tuple[Pos](Vector(innerAs, local("right"))))
        ))

        checker.typePattern(asPattern, tupleType) shouldBe Right(Map(
          "whole" -> tupleType,
          "first" -> CoreTypes.IntT,
          "left" -> CoreTypes.IntT,
          "right" -> CoreTypes.StringT
        ))
      }

      it("rejects duplicate variable bindings in patterns") {
        val duplicateTuple: Pos[LinkedPhase.Pattern[Pos]] =
          pos(LinkedPhase.Pattern.Tuple[Pos](Vector(local("x"), local("x"))))
        checker.typePattern(duplicateTuple, Type.tuple(CoreTypes.IntT, CoreTypes.StringT)) shouldBe
          Left(SemanticError.DuplicateDefinition("x"))

        val duplicateAs: Pos[LinkedPhase.Pattern[Pos]] = pos(LinkedPhase.Pattern.As[Pos](
          pos(LinkedInfo.Local(0, 0, "x", PatternBinding)),
          pos(LinkedPhase.Pattern.Tuple[Pos](Vector(local("x"), local("y"))))
        ))
        checker.typePattern(duplicateAs, Type.tuple(CoreTypes.IntT, CoreTypes.StringT)) shouldBe
          Left(SemanticError.DuplicateDefinition("x"))
      }

      it("rejects tuple patterns when arity does not match") {
        val tupleType = Type.tuple(CoreTypes.IntT, CoreTypes.StringT, CoreTypes.BooleanT)
        val pattern: Pos[LinkedPhase.Pattern[Pos]] =
          pos(LinkedPhase.Pattern.Tuple[Pos](Vector(local("left"), local("right"))))

        checker.typePattern(pattern, tupleType) shouldBe
          Left(SemanticError.TypeMismatch(tupleType, Type.tuple(Type.Top, Type.Top)))
      }

      it("rejects tuple patterns when one union alternative is not a tuple") {
        val tupleType = Type.tuple(CoreTypes.IntT, CoreTypes.StringT)
        val targetType = Type.union(tupleType, CoreTypes.IntT)
        val pattern: Pos[LinkedPhase.Pattern[Pos]] =
          pos(LinkedPhase.Pattern.Tuple[Pos](Vector(local("left"), local("right"))))

        checker.typePattern(pattern, targetType) shouldBe a[Left[_, _]]
      }

      it("narrows typed patterns and rejects disjoint patterns") {
        val pattern = typed(local("value"), CoreTypes.IntT)
        checker.typePattern(pattern, Type.Top) shouldBe Right(Map("value" -> CoreTypes.IntT))

        val unionType = Type.union(CoreTypes.IntT, CoreTypes.StringT)
        checker.typePattern(typed(local("v1"), CoreTypes.IntT), unionType) shouldBe Right(Map("v1" -> CoreTypes.IntT))
        checker.typePattern(typed(local("v2"), CoreTypes.StringT), unionType) shouldBe Right(Map("v2" -> CoreTypes.StringT))

        checker.typePattern(typed(local("value"), CoreTypes.StringT), CoreTypes.IntT) shouldBe
          Left(SemanticError.TypeMismatch(CoreTypes.IntT, CoreTypes.StringT))

        checker.typePattern(literalInt(41), CoreTypes.StringT) shouldBe
          Left(SemanticError.TypeMismatch(CoreTypes.StringT, CoreTypes.IntT))

        checker.typePattern(literalString("scaletta"), CoreTypes.IntT) shouldBe
          Left(SemanticError.TypeMismatch(CoreTypes.IntT, CoreTypes.StringT))

        checker.typePattern(literalBoolean(true), CoreTypes.IntT) shouldBe
          Left(SemanticError.TypeMismatch(CoreTypes.IntT, CoreTypes.BooleanT))
      }

      it("preserves potentially overlapping reference types when narrowing typed patterns") {
        val targetType = CoreTypes.StringT
        val ascribedType = optionType(CoreTypes.IntT)
        val narrowedType = scaletta.universe.typeUniverse.hierarchy
          .greatestLowerBound(targetType, ascribedType).asInstanceOf[ProperType[TypeId]]

        checker.typePattern(typed(local("value"), ascribedType), targetType) shouldBe
          Right(Map("value" -> narrowedType))
      }

      it("does not infer product arguments from an unrelated generic target") {
        val pattern = product("Some", local("value"))

        checker.typePattern(pattern, listType(CoreTypes.StringT)) shouldBe
          Right(Map("value" -> Type.Top))
      }

      it("recovers with top-typed bindings when a product constructor cannot be resolved") {
        val targetType = optionType(CoreTypes.IntT)
        checker.typePattern(product("UnknownProduct", local("value")), targetType) shouldBe
          Right(Map("value" -> Type.Top))

        val missingMetadata: Pos[LinkedPhase.Pattern[Pos]] =
          pos(LinkedPhase.Pattern.Product[Pos](pos(Right(CoreTypes.IntT)), Vector(local("value"))))
        checker.typePattern(missingMetadata, CoreTypes.IntT) shouldBe Right(Map("value" -> Type.Top))
      }

      it("rejects product patterns whose arity does not match the constructor") {
        checker.typePattern(product("Some"), optionType(CoreTypes.IntT)) shouldBe a[Left[_, _]]
        checker.typePattern(product("Some", local("first"), local("second")), optionType(CoreTypes.IntT)) shouldBe
          a[Left[_, _]]
      }

      it("detects duplicate bindings nested in product patterns") {
        val targetType = optionType(Type.tuple(CoreTypes.IntT, CoreTypes.StringT))
        val pattern = product("Some", tuple(local("value"), local("value")))

        checker.typePattern(pattern, targetType) shouldBe Left(SemanticError.DuplicateDefinition("value"))
      }

      it("types product patterns and binds generic field types") {
        val someCase = linkedCases("None match { case Some(value) => 1 }").head.value.pattern
        checker.typePattern(someCase, optionType(CoreTypes.IntT)) shouldBe Right(Map("value" -> CoreTypes.IntT))
        checker.typePattern(someCase, optionType(CoreTypes.StringT)) shouldBe Right(Map("value" -> CoreTypes.StringT))

        val nestedCase = linkedCases("None match { case Some((a, b)) => 1 }").head.value.pattern
        val tupleOpt = optionType(Type.tuple(CoreTypes.IntT, CoreTypes.BooleanT))
        checker.typePattern(nestedCase, tupleOpt) shouldBe Right(Map(
          "a" -> CoreTypes.IntT,
          "b" -> CoreTypes.BooleanT
        ))
      }
    }

    describe("declaration irrefutability") {
      it("accepts tuple and as patterns when their elements are total") {
        val tupleType = Type.tuple(CoreTypes.IntT, CoreTypes.StringT)
        val tuplePattern: Pos[LinkedPhase.Pattern[Pos]] =
          pos(LinkedPhase.Pattern.Tuple[Pos](Vector(local("left"), local("right"))))
        checker.checkValPatternIrrefutable(tuplePattern, tupleType) shouldBe None

        val asPattern: Pos[LinkedPhase.Pattern[Pos]] = pos(LinkedPhase.Pattern.As[Pos](
          pos(LinkedInfo.Local(0, 0, "whole", PatternBinding)), tuplePattern
        ))
        checker.checkValPatternIrrefutable(asPattern, tupleType) shouldBe None
      }

      it("rejects literal and partial typed patterns") {
        checker.checkValPatternIrrefutable(literalInt(41), CoreTypes.IntT) shouldBe
          Some(SemanticError.RefutableValPattern("Pattern is refutable for type " + CoreTypes.IntT))
        checker.checkValPatternIrrefutable(typed(local("value"), CoreTypes.IntT), Type.Top) should not be empty
      }

      it("accepts total typed patterns when target type is a subtype of ascribed type") {
        checker.checkValPatternIrrefutable(typed(local("value"), Type.Top), CoreTypes.IntT) shouldBe None
        checker.checkValPatternIrrefutable(typed(local("value"), CoreTypes.IntT), CoreTypes.IntT) shouldBe None
      }

      it("preserves union alternatives when checking nested tuple fields") {
        val nestedTuple = Type.tuple(CoreTypes.IntT, Type.tuple(CoreTypes.BooleanT, CoreTypes.StringT))
        val nestedPattern = tuple(typed(wildcard, CoreTypes.LongT), tuple(wildcard, wildcard))

        checker.checkValPatternIrrefutable(nestedPattern,
          Type.tuple(Type.union(CoreTypes.IntT, CoreTypes.LongT), Type.tuple(CoreTypes.BooleanT, CoreTypes.StringT))) should not be empty
        checker.checkValPatternIrrefutable(tuple(wildcard, tuple(wildcard, wildcard)),
          Type.union(nestedTuple, Type.tuple(CoreTypes.LongT, Type.tuple(CoreTypes.BooleanT, CoreTypes.StringT)))) shouldBe None
      }

      it("recursively checks nested fields of a single-constructor product") {
        val somePattern = linkedCases("None match { case Some((left, right)) => 1 }").head.value.pattern
        val productId = somePattern.value match {
          case LinkedPhase.Pattern.Product(typeId, _) => typeId
          case other => fail(s"Expected a product pattern, got $other")
        }
        val someType = optionType(Type.tuple(CoreTypes.IntT, CoreTypes.StringT))
        val exactProductType = checker.productType(productId.value, someType).getOrElse(fail("Missing Some product type"))
        val partialProduct: Pos[LinkedPhase.Pattern[Pos]] = pos(LinkedPhase.Pattern.Product[Pos](
          productId,
          Vector(tuple(literalInt(41), wildcard))
        ))

        checker.checkValPatternIrrefutable(somePattern, exactProductType) shouldBe None
        checker.checkValPatternIrrefutable(somePattern, someType) should not be empty
        checker.checkValPatternIrrefutable(partialProduct, exactProductType) should not be empty
        checker.checkValPatternIrrefutable(product("Some", wildcard), someType) should not be empty
      }

      it("accepts only Unit and BottomRef for their matching literal patterns") {
        checker.checkValPatternIrrefutable(literalUnit, CoreTypes.UnitT) shouldBe None
        checker.checkValPatternIrrefutable(literalUnit, CoreTypes.IntT) should not be empty
        checker.checkValPatternIrrefutable(literalNull, CoreTypes.NullT) shouldBe None
        checker.checkValPatternIrrefutable(literalNull, Type.Top) should not be empty
      }

      it("does not add an irrefutability error after typed-pattern type recovery") {
        val incompatible = typed(wildcard, CoreTypes.IntT)
        checker.checkValPatternIrrefutable(incompatible, CoreTypes.StringT) shouldBe None
        checker.checkValPatternIrrefutable(incompatible, CoreTypes.NothingT) shouldBe None
      }

      it("rejects a constructor pattern on Option") {
        val cases = linkedCases("None match { case Some(value) => 1; case _ => 0 }")
        checker.checkValPatternIrrefutable(cases.head.value.pattern, optionType(CoreTypes.IntT)) should not be empty
      }

      it("propagates generic product field types") {
        val pattern = linkedCases("None match { case Some(value) => 1 }").head.value.pattern
        withClue(s"Linked pattern: ${pattern.value}. ") {
          checker.typePattern(pattern, optionType(CoreTypes.IntT)) shouldBe Right(Map("value" -> CoreTypes.IntT))
        }
      }
    }

    describe("match coverage") {
      it("expands nested sums and substitutes generic leaf fields") {
        val fixture = nestedSumFixture()
        val nestedChecker = new PatternChecker(fixture.universe)
        nestedChecker.checkMatchExhaustiveness(fixture.firstLeaf, Vector(
          clause(product(fixture.firstLeaf, literalBoolean(true))),
          clause(product(fixture.firstLeaf, literalBoolean(false)))
        )) shouldBe empty
        val cases = Vector(
          clause(product(fixture.firstLeaf, literalBoolean(true))),
          clause(product(fixture.firstLeaf, literalBoolean(false))),
          clause(product(fixture.secondLeaf, wildcard)),
          clause(product(fixture.directLeaf, wildcard))
        )

        nestedChecker.checkMatchExhaustiveness(fixture.targetType, cases) shouldBe empty
      }

      it("renders missing nested and generic leaf witnesses") {
        val fixture = nestedSumFixture()
        val nestedChecker = new PatternChecker(fixture.universe)

        val missingLeaf = Vector(
          clause(product(fixture.firstLeaf, literalBoolean(true))),
          clause(product(fixture.firstLeaf, literalBoolean(false))),
          clause(product(fixture.directLeaf, wildcard))
        )
        nestedChecker.checkMatchExhaustiveness(fixture.targetType, missingLeaf) should contain(
          SemanticError.InexhaustiveMatch("missing: Second(_)")
        )

        val missingFieldValue = Vector(
          clause(product(fixture.firstLeaf, literalBoolean(true))),
          clause(product(fixture.secondLeaf, wildcard)),
          clause(product(fixture.directLeaf, wildcard))
        )
        nestedChecker.checkMatchExhaustiveness(fixture.targetType, missingFieldValue) should contain(
          SemanticError.InexhaustiveMatch("missing: First(false)")
        )
      }

      it("does not let guarded nested cases cover and detects unreachable nested cases") {
        val fixture = nestedSumFixture()
        val nestedChecker = new PatternChecker(fixture.universe)
        val guard: Pos[LinkedPhase.Expression[Pos]] = pos(LinkedPhase.Literal.True[Pos]())
        val guardedCases = Vector(
          clause(product(fixture.firstLeaf, wildcard), Some(guard)),
          clause(product(fixture.secondLeaf, wildcard)),
          clause(product(fixture.directLeaf, wildcard))
        )
        nestedChecker.checkMatchExhaustiveness(fixture.targetType, guardedCases) should contain(
          SemanticError.InexhaustiveMatch("missing: First(_)")
        )

        val cases = Vector(
          clause(product(fixture.firstLeaf, wildcard)),
          clause(product(fixture.firstLeaf, literalBoolean(true))),
          clause(product(fixture.secondLeaf, wildcard)),
          clause(product(fixture.directLeaf, wildcard))
        )
        nestedChecker.checkMatchExhaustiveness(fixture.targetType, cases) should contain(
          SemanticError.UnreachableCase()
        )
      }

      it("conservatively falls back for incomplete or cyclic nested sums") {
        val fixture = nestedSumFixture()
        val directCase = clause(product(fixture.directLeaf, wildcard))

        val incompleteErrors = new PatternChecker(fixture.incompleteUniverse)
          .checkMatchExhaustiveness(fixture.targetType, Vector(directCase))
        incompleteErrors should contain(SemanticError.InexhaustiveMatch("missing: _"))

        val cyclicErrors = new PatternChecker(fixture.cyclicUniverse)
          .checkMatchExhaustiveness(fixture.targetType, Vector(directCase))
        cyclicErrors should contain(SemanticError.InexhaustiveMatch("missing: _"))
      }

      it("does not treat missing product metadata as a zero-field constructor") {
        val typeUniverse = scaletta.universe.typeUniverse
        val someName = Packages.scaletta.qualify(StandardTypes.names.SomeT)
        val someConstructor = typeUniverse.nameIndex.get(someName) match {
          case Some(constructor: Type.Constructor[TypeId]) => constructor
          case other => fail(s"Expected Some type constructor, got $other")
        }
        val missingProductMetadata = typeUniverse.typeInfoMap.updated(
          someConstructor.name,
          typeUniverse.typeInfoMap(someConstructor.name).copy(patternTypeInfo = None)
        )
        val incompleteMetadataUniverse = new TypeUniverse(
          typeUniverse.nameIndex,
          typeUniverse.hierarchy,
          missingProductMetadata,
          typeUniverse.staticSingletonInfoMap
        )
        incompleteMetadataUniverse.getPatternTypeInfo(someConstructor.name) shouldBe None
        val cases = linkedCases("None match { case Some(41) => 1 }") :+ clause(nonePattern)

        new PatternExhaustiveness(incompleteMetadataUniverse)
          .analyze(optionType(CoreTypes.IntT), cases).errors should contain(
          SemanticError.InexhaustiveMatch("missing: _")
        )
      }

      it("terminates coverage analysis for recursive sealed constructor fields") {
        val typeUniverse = scaletta.universe.typeUniverse
        val optionName = Packages.scaletta.qualify(StandardTypes.names.OptionT)
        val someName = Packages.scaletta.qualify(StandardTypes.names.SomeT)
        val noneName = Packages.scaletta.qualify(StandardTypes.names.NoneT)
        val optionConstructor = typeUniverse.nameIndex.get(optionName) match {
          case Some(constructor: Type.Constructor[TypeId]) => constructor
          case other => fail(s"Expected Option type constructor, got $other")
        }
        val someConstructor = typeUniverse.nameIndex.get(someName) match {
          case Some(constructor: Type.Constructor[TypeId]) => constructor
          case other => fail(s"Expected Some type constructor, got $other")
        }
        val noneType = typeUniverse.nameIndex.get(noneName) match {
          case Some(singleton: Type.Singleton[TypeId]) => singleton
          case other => fail(s"Expected None singleton type, got $other")
        }
        val recursiveField = TypeApplier.fromNode(optionConstructor).applyAll(Type.variable(0))
        val recursiveSome = TypeApplier.fromNode(someConstructor).applyAll(recursiveField)
        val recursiveTypeInfo = typeUniverse.typeInfoMap
          .updated(optionConstructor.name, typeUniverse.typeInfoMap(optionConstructor.name).withPatternTypeInfo(
            PatternTypeInfo.Sum(Vector(recursiveSome, noneType), Vector("Some(_)", "None"))
          ))
          .updated(someConstructor.name, typeUniverse.typeInfoMap(someConstructor.name).withPatternTypeInfo(
            PatternTypeInfo.Product(Vector(recursiveField))
          ))
        val recursiveUniverse = new TypeUniverse(
          typeUniverse.nameIndex,
          typeUniverse.hierarchy,
          recursiveTypeInfo,
          typeUniverse.staticSingletonInfoMap
        )

        val recursiveExhaustiveness = new PatternExhaustiveness(recursiveUniverse)
        val recursiveOptionType = optionType(CoreTypes.IntT)
        recursiveExhaustiveness
          .analyze(recursiveOptionType, Vector(clause(nonePattern))).errors should contain(
          SemanticError.InexhaustiveMatch("missing: Some(_)")
        )

        val complete = linkedCases("None match { case Some(_) => 1 }") :+ clause(nonePattern)
        recursiveExhaustiveness.analyze(recursiveOptionType, complete).errors shouldBe empty
      }

      it("recognizes both Boolean literals and reports the missing literal") {
        checker.checkMatchExhaustiveness(CoreTypes.BooleanT,
          Vector(clause(literalBoolean(true)), clause(literalBoolean(false)))) shouldBe empty
        checker.checkMatchExhaustiveness(CoreTypes.BooleanT,
          Vector(clause(literalBoolean(true)))) should contain(SemanticError.InexhaustiveMatch("missing: false"))
        checker.checkMatchExhaustiveness(CoreTypes.BooleanT,
          Vector(clause(literalBoolean(false)))) should contain(SemanticError.InexhaustiveMatch("missing: true"))
      }

      it("uses typed slices to cover a union of types") {
        val complete = Vector(
          clause(typed(wildcard, CoreTypes.IntT)),
          clause(typed(wildcard, CoreTypes.StringT))
        )
        checker.checkMatchExhaustiveness(Type.union(CoreTypes.IntT, CoreTypes.StringT), complete) shouldBe empty

        val incomplete = Vector(
          clause(typed(wildcard, CoreTypes.IntT))
        )
        checker.checkMatchExhaustiveness(Type.union(CoreTypes.IntT, CoreTypes.StringT), incomplete) should contain(
          SemanticError.InexhaustiveMatch("missing: _ : String")
        )

        val tupleType = Type.tuple(CoreTypes.BooleanT, CoreTypes.BooleanT)
        checker.checkMatchExhaustiveness(Type.union(tupleType, CoreTypes.StringT), Vector(
          clause(tuple(literalBoolean(true), literalBoolean(true)))
        )) should contain(
          SemanticError.InexhaustiveMatch("missing: (true, false)")
        )
      }

      it("does not double-count overlapping union slices") {
        val overlappingUnion = Type.union(CoreTypes.IntT, Type.TopValue)
        val complete = Vector(
          clause(typed(wildcard, CoreTypes.IntT)),
          clause(typed(wildcard, Type.TopValue))
        )
        checker.checkMatchExhaustiveness(overlappingUnion, complete) shouldBe empty

        val incomplete = Vector(clause(typed(wildcard, CoreTypes.IntT)))
        checker.checkMatchExhaustiveness(overlappingUnion, incomplete) should not be empty
      }

      it("covers Option constructors and reports a missing constructor") {
        val someCase = linkedCases("None match { case Some(_) => 1 }").head
        val complete = Vector(someCase, clause(nonePattern))
        withClue(s"Linked patterns: ${complete.map(_.value.pattern.value)}. ") {
          checker.checkMatchExhaustiveness(optionType(CoreTypes.IntT), complete) shouldBe empty
        }

        val missingNone = linkedCases("None match { case Some(_) => 1 }")
        checker.checkMatchExhaustiveness(optionType(CoreTypes.IntT), missingNone) should contain(
          SemanticError.InexhaustiveMatch("missing: None")
        )

        val missingSome = Vector(clause(nonePattern))
        checker.checkMatchExhaustiveness(optionType(CoreTypes.IntT), missingSome) should contain(
          SemanticError.InexhaustiveMatch("missing: Some(_)")
        )
      }

      it("preserves nested constructor-field coverage") {
        val completeSomeCases = linkedCases("None match { case Some(true) => 1; case Some(false) => 2 }")
        val complete = completeSomeCases :+ clause(nonePattern)
        checker.checkMatchExhaustiveness(optionType(CoreTypes.BooleanT), complete) shouldBe empty

        val incompleteSomeCases = linkedCases("None match { case Some(true) => 1 }")
        val incomplete = incompleteSomeCases :+ clause(nonePattern)
        checker.checkMatchExhaustiveness(optionType(CoreTypes.BooleanT), incomplete) should contain(
          SemanticError.InexhaustiveMatch("missing: Some(false)")
        )
      }

      it("preserves coverage through nested Option products") {
        val nestedOptionType = optionType(optionType(CoreTypes.BooleanT))
        val nestedBooleanCases = linkedCases(
          "None match { case Some(Some(true)) => 1; case Some(Some(false)) => 2 }"
        )
        val innerNoneCase = clause(product("Some", nonePattern))
        val complete = nestedBooleanCases ++ Vector(innerNoneCase, clause(nonePattern))
        checker.checkMatchExhaustiveness(nestedOptionType, complete) shouldBe empty

        val incomplete = linkedCases("None match { case Some(Some(true)) => 1 }") ++
          Vector(innerNoneCase, clause(nonePattern))
        checker.checkMatchExhaustiveness(nestedOptionType, incomplete) should not be empty
      }

      it("handles tuple decomposition and synthesizes missing tuple component witnesses") {
        val tupleType = Type.tuple(CoreTypes.BooleanT, CoreTypes.IntT)
        val complete = Vector(
          clause(tuple(literalBoolean(true), wildcard)),
          clause(tuple(literalBoolean(false), wildcard))
        )
        checker.checkMatchExhaustiveness(tupleType, complete) shouldBe empty

        val incomplete = Vector(
          clause(tuple(literalBoolean(true), wildcard))
        )
        checker.checkMatchExhaustiveness(tupleType, incomplete) should contain(
          SemanticError.InexhaustiveMatch("missing: (false, _)")
        )
      }

      it("assembles Boolean tuple coverage across multiple matrix rows") {
        val tupleType = Type.tuple(CoreTypes.BooleanT, CoreTypes.BooleanT)
        val complete = Vector(
          clause(tuple(literalBoolean(true), literalBoolean(true))),
          clause(tuple(literalBoolean(true), literalBoolean(false))),
          clause(tuple(literalBoolean(false), wildcard))
        )
        checker.checkMatchExhaustiveness(tupleType, complete) shouldBe empty

        val incomplete = Vector(
          clause(tuple(literalBoolean(true), literalBoolean(true))),
          clause(tuple(literalBoolean(false), wildcard))
        )
        checker.checkMatchExhaustiveness(tupleType, incomplete) should contain(
          SemanticError.InexhaustiveMatch("missing: (true, false)")
        )
      }

      it("verifies open types require total fallback patterns and generates wildcard witnesses") {
        val openCasesIncomplete = Vector(clause(literalInt(41)), clause(literalInt(43)))
        checker.checkMatchExhaustiveness(CoreTypes.IntT, openCasesIncomplete) should contain(
          SemanticError.InexhaustiveMatch("missing: _")
        )

        val openCasesComplete = Vector(clause(literalInt(41)), clause(wildcard))
        checker.checkMatchExhaustiveness(CoreTypes.IntT, openCasesComplete) shouldBe empty

        val openStringCasesIncomplete = Vector(clause(literalString("forty-one")))
        checker.checkMatchExhaustiveness(CoreTypes.StringT, openStringCasesIncomplete) should not be empty

        val openStringCasesComplete = Vector(clause(literalString("forty-one")), clause(wildcard))
        checker.checkMatchExhaustiveness(CoreTypes.StringT, openStringCasesComplete) shouldBe empty
      }

      it("verifies Unit type coverage and reports missing Unit witness") {
        checker.checkMatchExhaustiveness(CoreTypes.UnitT, Vector(clause(literalUnit))) shouldBe empty
        checker.checkMatchExhaustiveness(CoreTypes.UnitT, Vector.empty) should contain(
          SemanticError.InexhaustiveMatch("missing: ()")
        )
      }

      it("spans inexhaustive diagnostics across the case list") {
        val singleCase = Vector(clauseAt(literalBoolean(true), 7, 18))
        val singleDiagnostic = checker.analyzeMatchExhaustiveness(CoreTypes.BooleanT, singleCase).diagnostics.last
        singleDiagnostic.positionTuple shouldBe(7, 18)

        val multipleCases = Vector(
          clauseAt(literalBoolean(true), 11, 22),
          clauseAt(literalBoolean(true), 29, 43)
        )
        val multipleDiagnostic = checker.analyzeMatchExhaustiveness(CoreTypes.BooleanT, multipleCases).diagnostics.last
        multipleDiagnostic.positionTuple shouldBe(11, 43)

        val emptyDiagnostic = checker.analyzeMatchExhaustiveness(CoreTypes.UnitT, Vector.empty).diagnostics.last
        emptyDiagnostic.positionTuple shouldBe(0, 0)
      }

      it("uses an explicit scrutinee range for inexhaustive diagnostics") {
        val begin = CharIndex(53)
        val end = CharIndex(59)
        val nonEmpty = checker.analyzeMatchExhaustiveness(
          CoreTypes.BooleanT,
          Vector(clauseAt(literalBoolean(true), 11, 22)),
          begin,
          end
        ).diagnostics.last
        nonEmpty.positionTuple shouldBe(53, 59)

        val empty = checker.analyzeMatchExhaustiveness(CoreTypes.UnitT, Vector.empty, begin, end).diagnostics.last
        empty.positionTuple shouldBe(53, 59)
      }

      it("reports redundant rows and does not let guarded rows cover") {
        checker.checkMatchExhaustiveness(CoreTypes.IntT,
          Vector(clause(wildcard), clause(literalInt(43)))) should contain(SemanticError.UnreachableCase())

        checker.checkMatchExhaustiveness(CoreTypes.IntT,
          Vector(clause(typed(wildcard, CoreTypes.IntT)), clause(literalInt(43)))) should contain(
          SemanticError.UnreachableCase()
        )

        checker.checkMatchExhaustiveness(CoreTypes.BooleanT,
          Vector(clause(literalBoolean(true)), clause(literalBoolean(false)), clause(wildcard))) should contain(
          SemanticError.UnreachableCase()
        )

        val someCase1 = linkedCases("None match { case Some(x) => 1 }").head
        val someCase2 = linkedCases("None match { case Some(y) => 2 }").head
        checker.checkMatchExhaustiveness(optionType(CoreTypes.IntT),
          Vector(someCase1, someCase2, clause(nonePattern))) should contain(
          SemanticError.UnreachableCase()
        )

        val guard: Pos[LinkedPhase.Expression[Pos]] = pos(LinkedPhase.Literal.True[Pos]())
        checker.checkMatchExhaustiveness(CoreTypes.BooleanT,
          Vector(clause(literalBoolean(true), Some(guard)), clause(literalBoolean(false)))) should contain(
          SemanticError.InexhaustiveMatch("missing: true")
        )

        checker.checkMatchExhaustiveness(CoreTypes.IntT,
          Vector(clause(wildcard, Some(guard)), clause(wildcard))) shouldBe empty

        checker.checkMatchExhaustiveness(CoreTypes.IntT,
          Vector(clause(wildcard), clause(literalInt(43), Some(guard)))) should contain(
          SemanticError.UnreachableCase()
        )

        val guardedDuplicate = checker.checkMatchExhaustiveness(CoreTypes.IntT,
          Vector(clause(literalInt(41), Some(guard)), clause(literalInt(41))))
        guardedDuplicate should contain(SemanticError.InexhaustiveMatch("missing: _"))
        guardedDuplicate should not contain SemanticError.UnreachableCase()
      }
    }
  }
}

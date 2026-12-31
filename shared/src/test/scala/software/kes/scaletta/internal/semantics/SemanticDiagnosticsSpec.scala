package software.kes.scaletta.internal.semantics

import org.scalatest.funspec.AnyFunSpec
import org.scalatest.matchers.should.Matchers
import software.kes.scaletta.api._
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.interpolators._
import software.kes.scaletta.internal.reporting.{CharIndex, LineMap, Pos}
import software.kes.scaletta.internal.types.{TypeNameIndex, TypeResolutionError}
import software.kes.scaletta.util.NonEmptyVector

final class SemanticDiagnosticsSpec extends AnyFunSpec with Matchers {

  private val lineMap: LineMap = LineMap.create()
  private val typeInt: ProperType[TypeId] = Type.nominal(TypeId(1))
  private val typeString: ProperType[TypeId] = Type.nominal(TypeId(3))
  private val typeBoolean: ProperType[TypeId] = Type.nominal(TypeId(5))

  private def createPosIdent(error: SemanticError, begin: Int = 0, end: Int = 5): Pos[LinkedPhase.Ident] =
    Pos(
      LinkedInfo.Error(error),
      CharIndex(begin),
      CharIndex(end)
    )

  describe("SemanticDiagnostics") {
    describe("error message formatting") {
      it("should format ForwardReference error") {
        val expr = LinkedPhase.Reference[Pos](createPosIdent(SemanticError.ForwardReference("count")))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Forward reference to 'count' is not allowed"
        diagnostics.head.begin shouldBe Position.of(1, 1)
        diagnostics.head.end shouldBe Position.of(1, 6)
      }

      it("should format RecursiveReference error") {
        val expr = LinkedPhase.Reference[Pos](createPosIdent(SemanticError.RecursiveReference("factorial"), begin = 2, end = 11))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Recursive reference to 'factorial' is not allowed"
        diagnostics.head.begin shouldBe Position.of(1, 3)
        diagnostics.head.end shouldBe Position.of(1, 12)
      }

      it("should format UnknownIdentifier error") {
        val expr = LinkedPhase.Reference[Pos](createPosIdent(SemanticError.UnknownIdentifier("missingVar")))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Unknown identifier 'missingVar'"
      }

      it("should format DuplicateDefinition error") {
        val expr = LinkedPhase.Reference[Pos](createPosIdent(SemanticError.DuplicateDefinition("x")))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Duplicate definition of 'x'"
      }

      it("should format TypeMismatch error") {
        val error = SemanticError.TypeMismatch(expected = typeInt, actual = typeString)
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Type mismatch: expected TypeId(1), found TypeId(3)"
      }

      it("should format ConditionNotBoolean error") {
        val error = SemanticError.ConditionNotBoolean(actual = typeInt)
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Condition expression must be of type Boolean, but found TypeId(1)"
      }

      it("should format UnboundExpressionNotUnit error") {
        val error = SemanticError.UnboundExpressionNotUnit(actual = typeInt)
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Unbound expression in block must be of type Unit, but found TypeId(1)"
      }

      it("should format NoSuchMethod error with arguments") {
        val error = SemanticError.NoSuchMethod(
          receiverType = typeInt,
          name = "plus",
          argTypes = Vector(typeString, typeBoolean)
        )
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "No matching method 'plus' on type TypeId(1) with arguments (TypeId(3), TypeId(5))"
      }

      it("should format NoSuchFunction error") {
        val error = SemanticError.NoSuchFunction(
          name = "compute",
          argTypes = Vector(typeInt)
        )
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "No matching function 'compute' with arguments (TypeId(1))"
      }

      it("should format AmbiguousCall error") {
        val error = SemanticError.AmbiguousCall(name = "process", candidateCount = 3)
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Ambiguous call to 'process' (3 candidates)"
      }

      it("should format NoSuchField error") {
        val error = SemanticError.NoSuchField(receiverType = typeString, name = "length")
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "No field 'length' found on type TypeId(3)"
      }

      it("should format NotCallable error") {
        val error = SemanticError.NotCallable(targetType = typeInt)
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Expression of type TypeId(1) cannot be called as a function"
      }

      it("should format NoSuchInterpolator error") {
        val error = SemanticError.NoSuchInterpolator("json")
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Unknown interpolator 'json'"
      }

      it("should format PositionalAfterNamed error") {
        val expr = LinkedPhase.Reference[Pos](createPosIdent(SemanticError.PositionalAfterNamed(), begin = 10, end = 15))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Positional arguments are not allowed after named arguments"
        diagnostics.head.begin shouldBe Position.of(1, 11)
        diagnostics.head.end shouldBe Position.of(1, 16)
      }

      it("should format UnknownParameterName error") {
        val error = SemanticError.UnknownParameterName(paramName = "timeout", targetName = "compute")
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Unknown parameter 'timeout' for 'compute'"
      }

      it("should format DuplicateArgument error") {
        val error = SemanticError.DuplicateArgument(paramName = "retries")
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Duplicate argument for parameter 'retries'"
      }

      it("should format MissingArgument error") {
        val error = SemanticError.MissingArgument(paramName = "host", targetName = "connect")
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Missing required argument for parameter 'host' of 'connect'"
      }

      it("should format TooManyArguments error") {
        val error = SemanticError.TooManyArguments(targetName = "configure", expectedCount = 3, actualCount = 5)
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Too many arguments for 'configure': expected 3, but got 5"
      }

      it("should format RefutableValPattern error") {
        val error = SemanticError.RefutableValPattern("Some(x) may fail for None")
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Pattern in val definition must be irrefutable: Some(x) may fail for None"
      }

      it("should format InexhaustiveMatch error") {
        val error = SemanticError.InexhaustiveMatch("missing case: None")
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Match expression is not exhaustive: missing case: None"
      }

      it("should preserve both positions when converting an inexhaustive-match error") {
        val error = SemanticError.InexhaustiveMatch("missing: false")
        val diagnostic = SemanticDiagnostics.toDiagnostic(Pos(error, CharIndex(4), CharIndex(17)), lineMap)

        diagnostic.message shouldBe "Match expression is not exhaustive: missing: false"
        diagnostic.begin shouldBe Position.of(1, 5)
        diagnostic.end shouldBe Position.of(1, 18)
      }

      it("should format UnreachableCase error") {
        val error = SemanticError.UnreachableCase()
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Unreachable case pattern in match expression"
      }

      it("should format UnsatisfiedContextRequirement error") {
        val error = SemanticError.UnsatisfiedContextRequirement(TypeId(47))
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Required runtime context 'TypeId(47)' is not satisfied"
      }

      it("should format LambdaArityMismatch error") {
        val error = SemanticError.LambdaArityMismatch(expectedArity = 1, actualArity = 2)
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Lambda arity mismatch: expected 1 parameters, but found 2"
      }
    }

    describe("complex type formatting in diagnostics") {
      it("should format applied types, functions, unions, and tuples") {
        val param = TypeParameter.invariant[TypeId]
        val appliedType = Type.applied(Type.nominal(TypeId(7)), TypeArgument(param, typeInt))
        val fnType = Type.function(typeInt, typeString)(typeBoolean)
        val tupleType = Type.tuple(typeInt, typeString)
        val unionType = Type.union(typeInt, typeString)
        val intersectionType = Type.intersection(typeInt, typeString)

        val errorApplied = SemanticError.TypeMismatch(appliedType, fnType)
        val diagApplied = SemanticDiagnostics.collect(LinkedPhase.Reference[Pos](createPosIdent(errorApplied)), lineMap)
        diagApplied.head.message shouldBe "Type mismatch: expected TypeId(7)[TypeId(1)], found (TypeId(1), TypeId(3)) => TypeId(5)"

        val errorTuple = SemanticError.TypeMismatch(tupleType, unionType)
        val diagTuple = SemanticDiagnostics.collect(LinkedPhase.Reference[Pos](createPosIdent(errorTuple)), lineMap)
        diagTuple.head.message should (include("TypeId(1)") and include("TypeId(3)"))

        val errorSpecial = SemanticError.TypeMismatch(Type.unit, Type.bottom)
        val diagSpecial = SemanticDiagnostics.collect(LinkedPhase.Reference[Pos](createPosIdent(errorSpecial)), lineMap)
        diagSpecial.head.message shouldBe "Type mismatch: expected Unit, found Nothing"
      }

      it("should format singleton types") {
        val localSingleton = Type.singleton(TermSymbolId.Local("myVar", 0, 0))
        val staticSingleton = Type.singleton(TermSymbolId.Static(QualifiedName.parseFull("org.example.MyObj")))

        val errorLocal = SemanticError.TypeMismatch(localSingleton, typeInt)
        val diagLocal = SemanticDiagnostics.collect(LinkedPhase.Reference[Pos](createPosIdent(errorLocal)), lineMap)
        diagLocal.head.message shouldBe "Type mismatch: expected myVar.type, found TypeId(1)"

        val errorStatic = SemanticError.TypeMismatch(staticSingleton, typeInt)
        val diagStatic = SemanticDiagnostics.collect(LinkedPhase.Reference[Pos](createPosIdent(errorStatic)), lineMap)
        diagStatic.head.message shouldBe "Type mismatch: expected org.example.MyObj.type, found TypeId(1)"
      }

      it("should format nested applied, function, tuple, union, and intersection types") {
        val unionType = Type.union(typeInt, typeString)
        val intersectionType = Type.intersection(typeBoolean, unionType)
        val appliedType = Type.applied(Type.nominal(TypeId(13)), TypeArgument(TypeParameter.invariant, unionType))
        val nestedType = Type.function(Type.tuple(appliedType, typeString))(intersectionType)
        val formatted = SemanticDiagnostics.formatType(nestedType)
        val parenthesizedUnion = formatted.contains("(TypeId(1) | TypeId(3))") ||
          formatted.contains("(TypeId(3) | TypeId(1))")

        formatted should include("TypeId(13)[")
        formatted should include(" | ")
        formatted should include("TypeId(5)")
        formatted should include(" & ")
        formatted should include(" => ")
        parenthesizedUnion shouldBe true
      }

      it("should format function types with zero and multiple parameters") {
        SemanticDiagnostics.formatType(Type.function()(typeInt)) shouldBe "() => TypeId(1)"
        SemanticDiagnostics.formatType(Type.function(typeInt, typeString)(typeBoolean)) shouldBe
          "(TypeId(1), TypeId(3)) => TypeId(5)"
      }

      it("should render registered names and fall back for padded and invalid type IDs") {
        val coreTypeId = TypeId(41)
        val constructorId = TypeId(47)
        val coreIndex = TypeNameIndex.empty.registerCore(
          QualifiedName.parseFull("example.Core"),
          Type.Nominal(coreTypeId)
        )
        val constructor = Type.constructor[TypeId](constructorId, NonEmptyVector(TypeParameter.invariant))
        val typeNameIndex = coreIndex.registerCore(QualifiedName.parseFull("example.Container"), constructor)
        val applied = Type.applied(
          constructor,
          TypeArgument(TypeParameter.invariant, Type.nominal(TypeId(53)))
        )

        SemanticDiagnostics.formatType(Type.Nominal(coreTypeId), typeNameIndex) shouldBe "example.Core"
        SemanticDiagnostics.formatType(applied, typeNameIndex) shouldBe "example.Container[TypeId(53)]"
        SemanticDiagnostics.formatType(Type.nominal(TypeId(43)), typeNameIndex) shouldBe "TypeId(43)"
        SemanticDiagnostics.formatType(Type.nominal(TypeId(-1)), typeNameIndex) shouldBe "TypeId(-1)"
        SemanticDiagnostics.formatSemanticError(
          SemanticError.TypeMismatch(Type.nominal(coreTypeId), Type.nominal(TypeId(43))),
          typeNameIndex
        ) shouldBe "Type mismatch: expected example.Core, found TypeId(43)"
      }
    }

    describe("variadic parameter and parameter group formatting") {
      it("should format formal parameters and variadic parameters with T* notation") {
        val param = FormalParameter(Name("level"), typeString)
        val variadic = VariadicParameter(Name("messages"), typeString)

        SemanticDiagnostics.formatParameter(param) shouldBe "level: TypeId(3)"
        SemanticDiagnostics.formatVariadicParameter(variadic) shouldBe "messages: TypeId(3)*"
      }

      it("should format parameter groups with fixed and variadic parameters") {
        val param1 = FormalParameter(Name("pattern"), typeString)
        val variadic = VariadicParameter(Name("args"), typeInt)
        val group = ParameterGroup.variadic(Vector(param1), variadic)

        SemanticDiagnostics.formatParameterGroup(group) shouldBe "(pattern: TypeId(3), args: TypeId(1)*)"
      }

      it("should format parameter groups with only fixed parameters") {
        val param1 = FormalParameter(Name("a"), typeInt)
        val param2 = FormalParameter(Name("b"), typeString)
        val group = ParameterGroup(Vector(param1, param2))

        SemanticDiagnostics.formatParameterGroup(group) shouldBe "(a: TypeId(1), b: TypeId(3))"
      }

      it("should format NoSuchFunction error for failed variadic call with multiple argument types") {
        val error = SemanticError.NoSuchFunction(
          name = "log",
          argTypes = Vector(typeString, typeInt, typeBoolean)
        )
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "No matching function 'log' with arguments (TypeId(3), TypeId(1), TypeId(5))"
      }

      it("should format NoSuchMethod error for failed variadic method call") {
        val error = SemanticError.NoSuchMethod(
          receiverType = typeString,
          name = "format",
          argTypes = Vector(typeString, typeInt)
        )
        val expr = LinkedPhase.Reference[Pos](createPosIdent(error))
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "No matching method 'format' on type TypeId(3) with arguments (TypeId(3), TypeId(1))"
      }
    }

    describe("type resolution error message formatting") {
      def createPosTypeIdent(error: TypeResolutionError, begin: Int = 0, end: Int = 5): Pos[LinkedPhase.TypeIdent[Pos]] =
        Pos(Left(error), CharIndex(begin), CharIndex(end))

      it("should format UnknownTerm error") {
        val expr = LinkedPhase.Typed[Pos](
          Pos(LinkedPhase.Literal.IntLiteral(1), CharIndex(0), CharIndex(1)),
          createPosTypeIdent(TypeResolutionError.UnknownTerm("NonExistent"))
        )
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Unknown term 'NonExistent'"
      }

      it("should format AmbiguousTerm error") {
        val expr = LinkedPhase.Typed[Pos](
          Pos(LinkedPhase.Literal.IntLiteral(1), CharIndex(0), CharIndex(1)),
          createPosTypeIdent(TypeResolutionError.AmbiguousTerm("None", 2))
        )
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Ambiguous term 'None' (2 candidates)"
      }

      it("should format ForwardReference error in type position") {
        val expr = LinkedPhase.Typed[Pos](
          Pos(LinkedPhase.Literal.IntLiteral(1), CharIndex(0), CharIndex(1)),
          createPosTypeIdent(TypeResolutionError.ForwardReference("y"))
        )
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Forward reference to 'y' is not allowed"
      }

      it("should format RecursiveReference error in type position") {
        val expr = LinkedPhase.Typed[Pos](
          Pos(LinkedPhase.Literal.IntLiteral(1), CharIndex(0), CharIndex(1)),
          createPosTypeIdent(TypeResolutionError.RecursiveReference("x"))
        )
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Recursive reference to 'x' is not allowed"
      }

      it("should format InvalidSingletonPath error") {
        val expr = LinkedPhase.Typed[Pos](
          Pos(LinkedPhase.Literal.IntLiteral(1), CharIndex(0), CharIndex(1)),
          createPosTypeIdent(TypeResolutionError.InvalidSingletonPath("a.b()"))
        )
        val diagnostics = SemanticDiagnostics.collect(expr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Invalid singleton path 'a.b()'"
      }
    }

    describe("interpolated string diagnostics") {
      it("should collect diagnostic from unknown interpolator") {
        val error = SemanticError.NoSuchInterpolator("customSql")
        val interp = LinkedPhase.InterpolatedString[Pos](
          LinkedInterpolator.Error(error),
          Some(Pos("select * from ", CharIndex(0), CharIndex(14))),
          Vector.empty
        )
        val posExpr: Pos[LinkedPhase.Expression[Pos]] = Pos(interp, CharIndex(0), CharIndex(20))
        val diagnostics = SemanticDiagnostics.collect(posExpr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Unknown interpolator 'customSql'"
        diagnostics.head.begin shouldBe Position.of(1, 1)
        diagnostics.head.end shouldBe Position.of(1, 21)
      }

      it("should collect diagnostics nested within interpolator segments") {
        val errIdent = Pos[LinkedPhase.Ident](LinkedInfo.Error(SemanticError.UnknownIdentifier("missingVar")), CharIndex(10), CharIndex(20))
        val segmentExpr = Pos[LinkedPhase.Expression[Pos]](LinkedPhase.Reference[Pos](errIdent), CharIndex(10), CharIndex(20))
        val interp = LinkedPhase.InterpolatedString[Pos](
          LinkedInterpolator.S,
          Some(Pos("hello ", CharIndex(0), CharIndex(6))),
          Vector(LinkedPhase.InterpolatorSegment[Pos](segmentExpr, Some(Pos(" world", CharIndex(20), CharIndex(26))), None))
        )
        val posExpr: Pos[LinkedPhase.Expression[Pos]] = Pos(interp, CharIndex(0), CharIndex(26))
        val diagnostics = SemanticDiagnostics.collect(posExpr, lineMap)

        diagnostics should have size 1
        diagnostics.head.message shouldBe "Unknown identifier 'missingVar'"
      }
    }

    describe("companion object direct conversion methods") {
      it("should convert Pos[SemanticError] to DiagnosticMessage via toDiagnostic") {
        val error: SemanticError = SemanticError.ForwardReference("alpha")
        val posError: Pos[SemanticError] = Pos(error, CharIndex(5), CharIndex(17))
        val diag = SemanticDiagnostics.toDiagnostic(posError, lineMap)

        diag.message shouldBe "Forward reference to 'alpha' is not allowed"
        diag.begin shouldBe lineMap.indexToPosition(CharIndex(5))
        diag.end shouldBe lineMap.indexToPosition(CharIndex(17))
      }

      it("should convert Vector[Pos[SemanticError]] to Vector[DiagnosticMessage] preserving order via toDiagnostics") {
        val err1: Pos[SemanticError] = Pos(SemanticError.UnknownIdentifier("x"), CharIndex(2), CharIndex(3))
        val err2: Pos[SemanticError] = Pos(SemanticError.DuplicateDefinition("y"), CharIndex(7), CharIndex(8))
        val err3: Pos[SemanticError] = Pos(SemanticError.InexhaustiveMatch("missing case"), CharIndex(11), CharIndex(19))

        val input = Vector(err1, err2, err3)
        val diagnostics = SemanticDiagnostics.toDiagnostics(input, lineMap)

        diagnostics should have size 3
        diagnostics(0).message shouldBe "Unknown identifier 'x'"
        diagnostics(0).begin shouldBe lineMap.indexToPosition(CharIndex(2))
        diagnostics(1).message shouldBe "Duplicate definition of 'y'"
        diagnostics(1).begin shouldBe lineMap.indexToPosition(CharIndex(7))
        diagnostics(2).message shouldBe "Match expression is not exhaustive: missing case"
        diagnostics(2).begin shouldBe lineMap.indexToPosition(CharIndex(11))
      }

      it("should return empty vector for empty input via toDiagnostics") {
        val diagnostics = SemanticDiagnostics.toDiagnostics(Vector.empty, lineMap)
        diagnostics shouldBe empty
      }
    }

    describe("formatSemanticError on companion object") {
      it("should format all SemanticError variants directly") {
        SemanticDiagnostics.formatSemanticError(SemanticError.ForwardReference("item")) shouldBe
          "Forward reference to 'item' is not allowed"
        SemanticDiagnostics.formatSemanticError(SemanticError.RecursiveReference("calc")) shouldBe
          "Recursive reference to 'calc' is not allowed"
        SemanticDiagnostics.formatSemanticError(SemanticError.UnknownIdentifier("missing")) shouldBe
          "Unknown identifier 'missing'"
        SemanticDiagnostics.formatSemanticError(SemanticError.DuplicateDefinition("duplicated")) shouldBe
          "Duplicate definition of 'duplicated'"
        SemanticDiagnostics.formatSemanticError(SemanticError.TypeMismatch(typeInt, typeString)) shouldBe
          "Type mismatch: expected TypeId(1), found TypeId(3)"
        SemanticDiagnostics.formatSemanticError(SemanticError.ConditionNotBoolean(typeInt)) shouldBe
          "Condition expression must be of type Boolean, but found TypeId(1)"
        SemanticDiagnostics.formatSemanticError(SemanticError.UnboundExpressionNotUnit(typeInt)) shouldBe
          "Unbound expression in block must be of type Unit, but found TypeId(1)"
        SemanticDiagnostics.formatSemanticError(SemanticError.NoSuchMethod(typeInt, "testMethod", Vector(typeString))) shouldBe
          "No matching method 'testMethod' on type TypeId(1) with arguments (TypeId(3))"
        SemanticDiagnostics.formatSemanticError(SemanticError.NoSuchFunction("testFunc", Vector(typeBoolean))) shouldBe
          "No matching function 'testFunc' with arguments (TypeId(5))"
        SemanticDiagnostics.formatSemanticError(SemanticError.AmbiguousCall("ambigFunc", 43)) shouldBe
          "Ambiguous call to 'ambigFunc' (43 candidates)"
        SemanticDiagnostics.formatSemanticError(SemanticError.NoSuchField(typeString, "lengthField")) shouldBe
          "No field 'lengthField' found on type TypeId(3)"
        SemanticDiagnostics.formatSemanticError(SemanticError.NotCallable(typeInt)) shouldBe
          "Expression of type TypeId(1) cannot be called as a function"
        SemanticDiagnostics.formatSemanticError(SemanticError.NoSuchInterpolator("customInterp")) shouldBe
          "Unknown interpolator 'customInterp'"
        SemanticDiagnostics.formatSemanticError(SemanticError.TooManyArguments("configure", 3, 5)) shouldBe
          "Too many arguments for 'configure': expected 3, but got 5"
        SemanticDiagnostics.formatSemanticError(SemanticError.RefutableValPattern("pattern desc")) shouldBe
          "Pattern in val definition must be irrefutable: pattern desc"
        SemanticDiagnostics.formatSemanticError(SemanticError.InexhaustiveMatch("missing 41")) shouldBe
          "Match expression is not exhaustive: missing 41"
        SemanticDiagnostics.formatSemanticError(SemanticError.UnreachableCase()) shouldBe
          "Unreachable case pattern in match expression"
        SemanticDiagnostics.formatSemanticError(SemanticError.UnsatisfiedContextRequirement(TypeId(47))) shouldBe
          "Required runtime context 'TypeId(47)' is not satisfied"
        SemanticDiagnostics.formatSemanticError(SemanticError.SplatNonCollection(typeInt)) shouldBe
          "Sequence argument (: _*) requires a collection type, but found TypeId(1)"
        SemanticDiagnostics.formatSemanticError(SemanticError.UnresolvedTypeParameter(typeInt)) shouldBe
          "Cannot resolve type parameter 'TypeId(1)' without contextual type or fallback"
        SemanticDiagnostics.formatSemanticError(SemanticError.PositionalAfterNamed()) shouldBe
          "Positional arguments are not allowed after named arguments"
        SemanticDiagnostics.formatSemanticError(SemanticError.UnknownParameterName("extra", "configure")) shouldBe
          "Unknown parameter 'extra' for 'configure'"
        SemanticDiagnostics.formatSemanticError(SemanticError.DuplicateArgument("name")) shouldBe
          "Duplicate argument for parameter 'name'"
        SemanticDiagnostics.formatSemanticError(SemanticError.MissingArgument("required", "configure")) shouldBe
          "Missing required argument for parameter 'required' of 'configure'"
        SemanticDiagnostics.formatSemanticError(SemanticError.LambdaArityMismatch(2, 3)) shouldBe
          "Lambda arity mismatch: expected 2 parameters, but found 3"
        SemanticDiagnostics.formatSemanticError(SemanticError.TypeArgumentArityMismatch(1, 3)) shouldBe
          "Type argument arity mismatch: expected 1, but got 3"
        SemanticDiagnostics.formatSemanticError(SemanticError.NoSuchMethod(typeInt, "zero", Vector.empty)) shouldBe
          "No matching method 'zero' on type TypeId(1) with arguments ()"
        SemanticDiagnostics.formatSemanticError(SemanticError.NoSuchFunction("zero", Vector.empty)) shouldBe
          "No matching function 'zero' with arguments ()"
        SemanticDiagnostics.formatSemanticError(SemanticError.TypeResolution(TypeResolutionError.UnknownType("Missing"))) shouldBe
          "Unknown type 'Missing'"
      }
    }

    describe("all type resolution error message variants") {
      it("should format every TypeResolutionError variant") {
        val errors = Vector(
          TypeResolutionError.UnknownType("Missing") -> "Unknown type 'Missing'",
          TypeResolutionError.AmbiguousType("Choice", 3) -> "Ambiguous type 'Choice' (3 candidates)",
          TypeResolutionError.NotAProperType("Alias") -> "Type 'Alias' is not a proper type",
          TypeResolutionError.NotApplicable("Option") -> "Type 'Option' is not applicable",
          TypeResolutionError.WrongArity("Option", 1, 3) -> "Type 'Option' expects 1 type arguments, but got 3",
          TypeResolutionError.UnknownTerm("missing") -> "Unknown term 'missing'",
          TypeResolutionError.AmbiguousTerm("None", 3) -> "Ambiguous term 'None' (3 candidates)",
          TypeResolutionError.ForwardReference("later") -> "Forward reference to 'later' is not allowed",
          TypeResolutionError.RecursiveReference("self") -> "Recursive reference to 'self' is not allowed",
          TypeResolutionError.InvalidSingletonPath("a.b()") -> "Invalid singleton path 'a.b()'"
        )

        errors.foreach { case (error, expected) =>
          SemanticDiagnostics.formatTypeResolutionError(error) shouldBe expected
        }
      }
    }

    describe("block error accumulation and positional precision") {
      it("should convert accumulated block errors with exact line and column ranges") {
        val lineMapWithNewlines = LineMap.create()
          .addLineBegin(CharIndex(15))
          .addLineBegin(CharIndex(29))
          .addLineBegin(CharIndex(45))

        val err1: Pos[SemanticError] = Pos(SemanticError.DuplicateDefinition("a"), CharIndex(19), CharIndex(20))
        val err2: Pos[SemanticError] = Pos(SemanticError.UnboundExpressionNotUnit(typeInt), CharIndex(30), CharIndex(32))
        val err3: Pos[SemanticError] = Pos(SemanticError.TypeMismatch(typeInt, typeString), CharIndex(50), CharIndex(60))

        val accumulated = Vector(err1, err2, err3)
        val diagnostics = SemanticDiagnostics.toDiagnostics(accumulated, lineMapWithNewlines)

        diagnostics should have size 3
        diagnostics(0).message shouldBe "Duplicate definition of 'a'"
        diagnostics(0).begin shouldBe Position.of(2, 5)
        diagnostics(0).end shouldBe Position.of(2, 6)

        diagnostics(1).message shouldBe "Unbound expression in block must be of type Unit, but found TypeId(1)"
        diagnostics(1).begin shouldBe Position.of(3, 2)
        diagnostics(1).end shouldBe Position.of(3, 4)

        diagnostics(2).message shouldBe "Type mismatch: expected TypeId(1), found TypeId(3)"
        diagnostics(2).begin shouldBe Position.of(4, 6)
        diagnostics(2).end shouldBe Position.of(4, 16)
      }
    }
  }
}

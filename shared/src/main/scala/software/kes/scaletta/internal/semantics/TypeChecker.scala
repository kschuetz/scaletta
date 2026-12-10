package software.kes.scaletta.internal.semantics

import software.kes.scaletta.api._
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.builtins.{MethodResolver, NativeFunctionDefinition, OverloadResolver, ResolutionError}
import software.kes.scaletta.internal.interpolators.LinkedInterpolator
import software.kes.scaletta.internal.library.standard.StandardTypes
import software.kes.scaletta.internal.reporting.{CharIndex, Pos}
import software.kes.scaletta.internal.runtime.CoreTypes
import software.kes.scaletta.internal.symbols.SignatureQuery
import software.kes.scaletta.internal.types.{TypeResolutionError, TypeUnification, TypeUniverse}
import software.kes.scaletta.util.VectorTwoPlus

object TypeChecker {
  def create(typeUniverse: TypeUniverse,
             methodResolver: MethodResolver,
             linker: Linker): TypeChecker =
    new TypeChecker(typeUniverse, methodResolver, linker)

  def create(universe: software.kes.scaletta.internal.Universe,
             importScope: ImportScope = ImportScope.default): TypeChecker =
    new TypeChecker(universe.typeUniverse, universe, Linker.create(universe, importScope))

  private[semantics] sealed trait CandidateExpectedTypeResult

  private[semantics] object CandidateExpectedTypeResult {
    final case class Expected(expectedType: ProperType[TypeId]) extends CandidateExpectedTypeResult

    case object None extends CandidateExpectedTypeResult

    case object DivergentConflict extends CandidateExpectedTypeResult
  }
}

final class TypeChecker private(typeUniverse: TypeUniverse,
                                methodResolver: MethodResolver,
                                linker: Linker) {

  import TypeChecker._
  private val patternChecker: PatternChecker = new PatternChecker(typeUniverse)

  def typeCheck(input: Pos[LinkedPhase.Expression[Pos]],
                initialScope: UnifiedScope = UnifiedScope.empty): TypeCheckingResult = {
    val (attr, state) = checkPosExpression(input, initialScope, State.empty)
    TypeCheckingResult(attr, state.errors, state.requiredContexts)
  }

  def typeCheck(input: LinkedPhase.Expression[Pos]): TypeCheckingResult =
    typeCheck(Pos(input, CharIndex(0), CharIndex(0)))

  def typeCheckDesugared(input: Pos[DesugaredPhase.Expression[Pos]],
                         initialScope: UnifiedScope = UnifiedScope.empty): TypeCheckingResult = {
    input.value match {
      case DesugaredPhase.Block(declarations, result) =>
        val (attr, state) = checkInterleavedBlock(declarations, result, input.begin, input.end, initialScope, State.empty)
        TypeCheckingResult(attr, state.errors, state.requiredContexts)
      case _ =>
        val linked = linker.linkPosExpression(input, initialScope)
        val (attr, state) = checkPosExpression(linked, initialScope, State.empty)
        TypeCheckingResult(attr, state.errors, state.requiredContexts)
    }
  }

  def typeCheckDesugared(input: DesugaredPhase.Expression[Pos]): TypeCheckingResult =
    typeCheckDesugared(Pos(input, CharIndex(0), CharIndex(0)))

  private case class State(errors: Vector[Pos[SemanticError]],
                           requiredContexts: Set[RuntimeContextId]) {
    def addError(err: Pos[SemanticError]): State =
      copy(errors = errors :+ err)

    def addErrors(errs: Vector[Pos[SemanticError]]): State =
      copy(errors = errors ++ errs)

    def addContexts(contexts: Set[RuntimeContextId]): State =
      copy(requiredContexts = requiredContexts ++ contexts)
  }

  private object State {
    val empty: State = State(Vector.empty, Set.empty)
  }

  private def attrIdent(info: TypedInfo,
                        begin: CharIndex,
                        end: CharIndex,
                        tpe: ProperType[TypeId]): Attributed[TypedPhase.Ident] =
    Attributed[TypedPhase.Ident](info, begin, end, tpe)

  private def attrTypeIdent(typ: Either[TypeResolutionError, ProperType[TypeId]],
                            begin: CharIndex,
                            end: CharIndex,
                            tpe: ProperType[TypeId]): Attributed[TypedPhase.TypeIdent[Attributed]] =
    Attributed[TypedPhase.TypeIdent[Attributed]](typ, begin, end, tpe)

  private def checkPosExpression(posExpr: Pos[LinkedPhase.Expression[Pos]],
                                 scope: UnifiedScope,
                                 state: State,
                                 expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], State) = {
    posExpr.value match {
      case lit: LinkedPhase.Literal[Pos] @unchecked =>
        val (attrLit, nextSt) = checkLiteral(lit, posExpr.begin, posExpr.end, state)
        (Attributed[TypedPhase.Expression[Attributed]](attrLit.value, posExpr.begin, posExpr.end, attrLit.properType), nextSt)

      case LinkedPhase.Expression.Error(err) =>
        (Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Expression.Error[Attributed](err), posExpr.begin, posExpr.end, CoreTypes.NothingT), state)

      case LinkedPhase.Reference(id) =>
        checkReference(id, posExpr.begin, posExpr.end, scope, state, expectedType)

      case LinkedPhase.Select(qualifier, name) =>
        checkSelect(qualifier, name, posExpr.begin, posExpr.end, scope, state, expectedType)

      case LinkedPhase.Typed(expression, ascription) =>
        checkTyped(expression, ascription, posExpr.begin, posExpr.end, scope, state)

      case LinkedPhase.Tuple(elements) =>
        checkTuple(elements, posExpr.begin, posExpr.end, scope, state)

      case LinkedPhase.Conditional(condition, thenBranch, elseBranch) =>
        checkConditional(condition, thenBranch, elseBranch, posExpr.begin, posExpr.end, scope, state, expectedType)

      case LinkedPhase.Lambda(params, body) =>
        checkLambda(params, body, posExpr.begin, posExpr.end, scope, state, expectedType)

      case LinkedPhase.InterpolatedString(interpolator, initial, segments) =>
        checkInterpolatedString(interpolator, initial, segments, posExpr.begin, posExpr.end, scope, state)

      case LinkedPhase.Call.Infix(left, operation, typeArgs, right) =>
        checkCallInfix(left, operation, typeArgs, right, posExpr.begin, posExpr.end, scope, state, expectedType)

      case LinkedPhase.Call.Standard(target, typeArgs, args) =>
        checkCallStandard(target, typeArgs, args, posExpr.begin, posExpr.end, scope, state, expectedType)

      case LinkedPhase.Block(declarations, result) =>
        checkBlock(declarations, result, posExpr.begin, posExpr.end, scope, state, expectedType)

      case LinkedPhase.Match(expression, cases) =>
        checkMatch(expression, cases, posExpr.begin, posExpr.end, scope, state, expectedType)
    }
  }

  private def checkLiteral(lit: LinkedPhase.Literal[Pos],
                           begin: CharIndex,
                           end: CharIndex,
                           state: State): (Attributed[TypedPhase.Literal[Attributed]], State) = {
    val (typedLit, litType) = lit match {
      case LinkedPhase.Literal.IntLiteral(v) => (TypedPhase.Literal.IntLiteral[Attributed](v), CoreTypes.IntT)
      case LinkedPhase.Literal.LongLiteral(v) => (TypedPhase.Literal.LongLiteral[Attributed](v), CoreTypes.LongT)
      case LinkedPhase.Literal.FloatLiteral(v) => (TypedPhase.Literal.FloatLiteral[Attributed](v), CoreTypes.FloatT)
      case LinkedPhase.Literal.DoubleLiteral(v) => (TypedPhase.Literal.DoubleLiteral[Attributed](v), CoreTypes.DoubleT)
      case LinkedPhase.Literal.True() => (TypedPhase.Literal.True[Attributed](), CoreTypes.BooleanT)
      case LinkedPhase.Literal.False() => (TypedPhase.Literal.False[Attributed](), CoreTypes.BooleanT)
      case LinkedPhase.Literal.Null() => (TypedPhase.Literal.Null[Attributed](), CoreTypes.NullT)
      case LinkedPhase.Literal.CharLiteral(v) => (TypedPhase.Literal.CharLiteral[Attributed](v), CoreTypes.CharT)
      case LinkedPhase.Literal.StringLiteral(v) => (TypedPhase.Literal.StringLiteral[Attributed](v), CoreTypes.StringT)
      case LinkedPhase.Literal.UnitLiteral() => (TypedPhase.Literal.UnitLiteral[Attributed](), CoreTypes.UnitT)
    }
    val attr: Attributed[TypedPhase.Literal[Attributed]] = Attributed[TypedPhase.Literal[Attributed]](typedLit, begin, end, litType)
    (attr, state)
  }

  private def checkReference(id: Pos[LinkedPhase.Ident],
                             begin: CharIndex,
                             end: CharIndex,
                             scope: UnifiedScope,
                             state: State,
                             expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], State) = {
    id.value match {
      case LinkedInfo.Local(depth, slot, name, kind) =>
        scope.lookup(name) match {
          case Some((foundDepth, binding)) =>
            val boundType = binding.tpe.fold[ProperType[TypeId]](CoreTypes.AnyT)(identity)
            val typedInfo = TypedInfo.Local(foundDepth, binding.slot, name, binding.kind, boundType)
            val attrId = attrIdent(typedInfo, id.begin, id.end, boundType)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, boundType)
            (attr, state)
          case None =>
            val err = SemanticError.UnknownIdentifier(name)
            val s1 = state.addError(Pos(err, id.begin, id.end))
            val typedInfo = TypedInfo.Error(err)
            val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, CoreTypes.NothingT)
            (attr, s1)
        }

      case LinkedInfo.Bound(symbol) =>
        val tpe = symbol match {
          case NativeFunctionSymbolId(nfId) =>
            methodResolver.getNativeFunctionDefinition(nfId).fold[ProperType[TypeId]](Type.singleton(symbol)) { fnDef =>
              fnDef.returnType.asInstanceOf[ProperType[TypeId]]
            }
          case _ => Type.singleton(symbol)
        }
        val typedInfo = TypedInfo.Bound(symbol, tpe)
        val attrId = attrIdent(typedInfo, id.begin, id.end, tpe)
        val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, tpe)
        (attr, state)

      case LinkedInfo.StaticFunctionCandidates(name, _, candidates) =>
        OverloadResolver.resolveFunctionCall(typeUniverse, candidates, Vector.empty, Map.empty, expectedType) match {
          case Right(fnDef) =>
            val retType = fnDef.returnType.asInstanceOf[ProperType[TypeId]]
            val s1 = state.addContexts(fnDef.requireRuntimeContexts)
            val typedInfo = TypedInfo.StaticFunctionCall(fnDef, retType)
            val attrId = attrIdent(typedInfo, id.begin, id.end, retType)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, retType)
            (attr, s1)
          case Left(ResolutionError.NotFound) =>
            val err = SemanticError.NoSuchFunction(name, Vector.empty)
            val s1 = state.addError(Pos(err, id.begin, id.end))
            val typedInfo = TypedInfo.Error(err)
            val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, CoreTypes.NothingT)
            (attr, s1)
          case Left(ResolutionError.Ambiguous) =>
            val err = SemanticError.AmbiguousCall(name, candidates.size)
            val s1 = state.addError(Pos(err, id.begin, id.end))
            val typedInfo = TypedInfo.Error(err)
            val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, CoreTypes.NothingT)
            (attr, s1)
          case Left(ResolutionError.UnresolvedTypeParameter(v)) =>
            val err = SemanticError.UnresolvedTypeParameter(v)
            val s1 = state.addError(Pos(err, id.begin, id.end))
            val typedInfo = TypedInfo.Error(err)
            val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, CoreTypes.NothingT)
            (attr, s1)
        }

      case LinkedInfo.MethodCandidates(name, _, candidates) =>
        OverloadResolver.resolveFunctionCall(typeUniverse, candidates, Vector.empty, Map.empty, expectedType) match {
          case Right(fnDef) =>
            val retType = fnDef.returnType.asInstanceOf[ProperType[TypeId]]
            val s1 = state.addContexts(fnDef.requireRuntimeContexts)
            val typedInfo = TypedInfo.MethodCall(fnDef, retType)
            val attrId = attrIdent(typedInfo, id.begin, id.end, retType)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, retType)
            (attr, s1)
          case Left(ResolutionError.NotFound) =>
            val err = SemanticError.NoSuchFunction(name, Vector.empty)
            val s1 = state.addError(Pos(err, id.begin, id.end))
            val typedInfo = TypedInfo.Error(err)
            val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, CoreTypes.NothingT)
            (attr, s1)
          case Left(ResolutionError.Ambiguous) =>
            val err = SemanticError.AmbiguousCall(name, candidates.size)
            val s1 = state.addError(Pos(err, id.begin, id.end))
            val typedInfo = TypedInfo.Error(err)
            val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, CoreTypes.NothingT)
            (attr, s1)
          case Left(ResolutionError.UnresolvedTypeParameter(v)) =>
            val err = SemanticError.UnresolvedTypeParameter(v)
            val s1 = state.addError(Pos(err, id.begin, id.end))
            val typedInfo = TypedInfo.Error(err)
            val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, CoreTypes.NothingT)
            (attr, s1)
        }

      case LinkedInfo.AmbiguousName(name, candidateCount) =>
        val err = SemanticError.AmbiguousCall(name, candidateCount)
        val s1 = state.addError(Pos(err, id.begin, id.end))
        val typedInfo = TypedInfo.Error(err)
        val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
        val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, CoreTypes.NothingT)
        (attr, s1)

      case LinkedInfo.FieldSite(name) =>
        val err = SemanticError.UnknownIdentifier(name)
        val s1 = state.addError(Pos(err, id.begin, id.end))
        val typedInfo = TypedInfo.Error(err)
        val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
        val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, CoreTypes.NothingT)
        (attr, s1)

      case LinkedInfo.Error(err) =>
        val s1 = state.addError(Pos(err, id.begin, id.end))
        val typedInfo = TypedInfo.Error(err)
        val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
        val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, CoreTypes.NothingT)
        (attr, s1)
    }
  }

  private def attrNamespaceQualifier(expr: Pos[LinkedPhase.Expression[Pos]]): Attributed[TypedPhase.Expression[Attributed]] = {
    expr.value match {
      case LinkedPhase.Reference(id) =>
        val attrId = attrIdent(TypedInfo.Local(0, 0, id.value.toString, LocalBindingKind.Val, CoreTypes.UnitT), id.begin, id.end, CoreTypes.UnitT)
        Attributed(TypedPhase.Reference(attrId), expr.begin, expr.end, CoreTypes.UnitT)
      case LinkedPhase.Select(q, n) =>
        val attrQ = attrNamespaceQualifier(q)
        val attrN = attrIdent(TypedInfo.FieldAccess(n.value.toString, CoreTypes.UnitT), n.begin, n.end, CoreTypes.UnitT)
        Attributed(TypedPhase.Select(attrQ, attrN), expr.begin, expr.end, CoreTypes.UnitT)
      case _ =>
        Attributed(TypedPhase.Literal.UnitLiteral(), expr.begin, expr.end, CoreTypes.UnitT)
    }
  }

  private def checkSelect(qualifier: Pos[LinkedPhase.Expression[Pos]],
                          name: Pos[LinkedPhase.Ident],
                          begin: CharIndex,
                          end: CharIndex,
                          scope: UnifiedScope,
                          state: State,
                          expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], State) = {
    name.value match {
      case LinkedInfo.StaticFunctionCandidates(nameStr, _, candidates) =>
        val qualAttr = attrNamespaceQualifier(qualifier)
        val s1 = state
        OverloadResolver.resolveFunctionCall(typeUniverse, candidates, Vector.empty, Map.empty, expectedType) match {
          case Right(fnDef) =>
            val retType = fnDef.returnType.asInstanceOf[ProperType[TypeId]]
            val s2 = s1.addContexts(fnDef.requireRuntimeContexts)
            val typedInfo = TypedInfo.StaticFunctionCall(fnDef, retType)
            val attrName = attrIdent(typedInfo, name.begin, name.end, retType)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), begin, end, retType)
            (attr, s2)
          case Left(ResolutionError.NotFound) =>
            val err = SemanticError.NoSuchFunction(nameStr, Vector.empty)
            val s2 = s1.addError(Pos(err, begin, end))
            val typedInfo = TypedInfo.Error(err)
            val attrName = attrIdent(typedInfo, name.begin, name.end, CoreTypes.NothingT)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), begin, end, CoreTypes.NothingT)
            (attr, s2)
          case Left(ResolutionError.Ambiguous) =>
            val err = SemanticError.AmbiguousCall(nameStr, candidates.size)
            val s2 = s1.addError(Pos(err, begin, end))
            val typedInfo = TypedInfo.Error(err)
            val attrName = attrIdent(typedInfo, name.begin, name.end, CoreTypes.NothingT)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), begin, end, CoreTypes.NothingT)
            (attr, s2)
          case Left(ResolutionError.UnresolvedTypeParameter(v)) =>
            val err = SemanticError.UnresolvedTypeParameter(v)
            val s2 = s1.addError(Pos(err, begin, end))
            val typedInfo = TypedInfo.Error(err)
            val attrName = attrIdent(typedInfo, name.begin, name.end, CoreTypes.NothingT)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), begin, end, CoreTypes.NothingT)
            (attr, s2)
        }

      case otherName =>
        val (qualAttr, s1) = checkPosExpression(qualifier, scope, state)
        val qualType = qualAttr.properType
        otherName match {
          case LinkedInfo.FieldSite(fieldName) =>
            qualType match {
              case Type.Tuple(elements) if fieldName.startsWith("_") =>
                fieldName.drop(1).toIntOption match {
                  case Some(idx) if idx >= 1 && idx <= elements.length =>
                    val elemType = elements(idx - 1)
                    val typedInfo = TypedInfo.FieldAccess(fieldName, elemType)
                    val attrName = attrIdent(typedInfo, name.begin, name.end, elemType)
                    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), begin, end, elemType)
                    (attr, s1)
                  case _ =>
                    val err = SemanticError.NoSuchField(qualType, fieldName)
                    val s2 = s1.addError(Pos(err, begin, end))
                    val typedInfo = TypedInfo.Error(err)
                    val attrName = attrIdent(typedInfo, name.begin, name.end, CoreTypes.NothingT)
                    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), begin, end, CoreTypes.NothingT)
                    (attr, s2)
                }
              case _ =>
                methodResolver.resolveBestMethod(qualType, Name(fieldName), SignatureQuery.empty) match {
                  case Right(fnDef) =>
                    val fieldType = fnDef.returnType.asInstanceOf[ProperType[TypeId]]
                    val s2 = s1.addContexts(fnDef.requireRuntimeContexts)
                    val typedInfo = TypedInfo.FieldAccess(fieldName, fieldType)
                    val attrName = attrIdent(typedInfo, name.begin, name.end, fieldType)
                    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), begin, end, fieldType)
                    (attr, s2)
                  case Left(ResolutionError.NotFound) =>
                    val err = SemanticError.NoSuchField(qualType, fieldName)
                    val s2 = s1.addError(Pos(err, begin, end))
                    val typedInfo = TypedInfo.Error(err)
                    val attrName = attrIdent(typedInfo, name.begin, name.end, CoreTypes.NothingT)
                    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), begin, end, CoreTypes.NothingT)
                    (attr, s2)
                  case Left(ResolutionError.Ambiguous) =>
                    val err = SemanticError.AmbiguousCall(fieldName, 2)
                    val s2 = s1.addError(Pos(err, begin, end))
                    val typedInfo = TypedInfo.Error(err)
                    val attrName = attrIdent(typedInfo, name.begin, name.end, CoreTypes.NothingT)
                    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), begin, end, CoreTypes.NothingT)
                    (attr, s2)
                  case Left(ResolutionError.UnresolvedTypeParameter(v)) =>
                    val err = SemanticError.UnresolvedTypeParameter(v)
                    val s2 = s1.addError(Pos(err, begin, end))
                    val typedInfo = TypedInfo.Error(err)
                    val attrName = attrIdent(typedInfo, name.begin, name.end, CoreTypes.NothingT)
                    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), begin, end, CoreTypes.NothingT)
                    (attr, s2)
                }
            }

          case LinkedInfo.MethodCandidates(nameStr, _, candidates) =>
            OverloadResolver.resolveMethodCall(typeUniverse, candidates, qualType, Vector.empty, Map.empty, expectedType) match {
              case Right(fnDef) =>
                val retType = fnDef.returnType.asInstanceOf[ProperType[TypeId]]
                val s2 = s1.addContexts(fnDef.requireRuntimeContexts)
                val typedInfo = TypedInfo.MethodCall(fnDef, retType)
                val attrName = attrIdent(typedInfo, name.begin, name.end, retType)
                val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), begin, end, retType)
                (attr, s2)
              case Left(ResolutionError.NotFound) =>
                val err = SemanticError.NoSuchMethod(qualType, nameStr, Vector.empty)
                val s2 = s1.addError(Pos(err, begin, end))
                val typedInfo = TypedInfo.Error(err)
                val attrName = attrIdent(typedInfo, name.begin, name.end, CoreTypes.NothingT)
                val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), begin, end, CoreTypes.NothingT)
                (attr, s2)
              case Left(ResolutionError.Ambiguous) =>
                val err = SemanticError.AmbiguousCall(nameStr, candidates.size)
                val s2 = s1.addError(Pos(err, begin, end))
                val typedInfo = TypedInfo.Error(err)
                val attrName = attrIdent(typedInfo, name.begin, name.end, CoreTypes.NothingT)
                val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), begin, end, CoreTypes.NothingT)
                (attr, s2)
              case Left(ResolutionError.UnresolvedTypeParameter(v)) =>
                val err = SemanticError.UnresolvedTypeParameter(v)
                val s2 = s1.addError(Pos(err, begin, end))
                val typedInfo = TypedInfo.Error(err)
                val attrName = attrIdent(typedInfo, name.begin, name.end, CoreTypes.NothingT)
                val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), begin, end, CoreTypes.NothingT)
                (attr, s2)
            }

          case LinkedInfo.Error(err) =>
            val s2 = s1.addError(Pos(err, name.begin, name.end))
            val typedInfo = TypedInfo.Error(err)
            val attrName = attrIdent(typedInfo, name.begin, name.end, CoreTypes.NothingT)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), begin, end, CoreTypes.NothingT)
            (attr, s2)

          case other =>
            val err = SemanticError.UnknownIdentifier(other.toString)
            val s2 = s1.addError(Pos(err, name.begin, name.end))
            val typedInfo = TypedInfo.Error(err)
            val attrName = attrIdent(typedInfo, name.begin, name.end, CoreTypes.NothingT)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), begin, end, CoreTypes.NothingT)
            (attr, s2)
        }
    }
  }

  private def checkTyped(expression: Pos[LinkedPhase.Expression[Pos]],
                         ascription: Pos[LinkedPhase.TypeIdent[Pos]],
                         begin: CharIndex,
                         end: CharIndex,
                         scope: UnifiedScope,
                         state: State): (Attributed[TypedPhase.Expression[Attributed]], State) = {
    val targetTypeOpt = ascription.value.toOption
    val (exprAttr, s1) = checkPosExpression(expression, scope, state, targetTypeOpt)
    val exprType = exprAttr.properType
    ascription.value match {
      case Right(targetType) =>
        val isSub = typeUniverse.hierarchy.isSubtype(exprType, targetType)
        val s2 = if (isSub) s1 else s1.addError(Pos(SemanticError.TypeMismatch(targetType, exprType), begin, end))
        val attrAscription = attrTypeIdent(Right(targetType), ascription.begin, ascription.end, targetType)
        val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Typed(exprAttr, attrAscription), begin, end, targetType)
        (attr, s2)
      case Left(typeErr) =>
        val s2 = s1.addError(Pos(SemanticError.TypeResolution(typeErr), ascription.begin, ascription.end))
        val attrAscription = attrTypeIdent(Left(typeErr), ascription.begin, ascription.end, CoreTypes.NothingT)
        val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Typed(exprAttr, attrAscription), begin, end, CoreTypes.NothingT)
        (attr, s2)
    }
  }

  private def checkTuple(elements: Vector[Pos[LinkedPhase.Expression[Pos]]],
                         begin: CharIndex,
                         end: CharIndex,
                         scope: UnifiedScope,
                         state: State): (Attributed[TypedPhase.Expression[Attributed]], State) = {
    case class TupleAcc(attrs: Vector[Attributed[TypedPhase.Expression[Attributed]]], st: State)
    val initial = TupleAcc(Vector.empty, state)
    val res = elements.foldLeft(initial) { (acc, el) =>
      val (attrEl, nextSt) = checkPosExpression(el, scope, acc.st)
      TupleAcc(acc.attrs :+ attrEl, nextSt)
    }
    val types = res.attrs.map(_.properType)
    val tupleType = if (types.size >= 2) {
      VectorTwoPlus.tryFrom(types).fold[ProperType[TypeId]](CoreTypes.UnitT)(Type.Tuple(_))
    } else if (types.size == 1) {
      types.head
    } else {
      CoreTypes.UnitT
    }
    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Tuple(res.attrs), begin, end, tupleType)
    (attr, res.st)
  }

  private def checkConditional(condition: Pos[LinkedPhase.Expression[Pos]],
                               thenBranch: Pos[LinkedPhase.Expression[Pos]],
                               elseBranch: Pos[LinkedPhase.Expression[Pos]],
                               begin: CharIndex,
                               end: CharIndex,
                               scope: UnifiedScope,
                               state: State,
                               expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], State) = {
    val (condAttr, s1) = checkPosExpression(condition, scope, state)
    val isCondBool = typeUniverse.hierarchy.isSubtype(condAttr.properType, CoreTypes.BooleanT)
    val s2 = if (isCondBool) s1 else s1.addError(Pos(SemanticError.ConditionNotBoolean(condAttr.properType), condition.begin, condition.end))
    val (thenAttr, s3) = checkPosExpression(thenBranch, scope, s2, expectedType)
    val (elseAttr, s4) = checkPosExpression(elseBranch, scope, s3, expectedType)
    val lubType = typeUniverse.hierarchy.leastUpperBound(thenAttr.properType, elseAttr.properType).asInstanceOf[ProperType[TypeId]]
    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Conditional(condAttr, thenAttr, elseAttr), begin, end, lubType)
    (attr, s4)
  }

  private def checkLambda(params: Vector[Pos[LinkedPhase.LambdaParameter[Pos]]],
                          body: Pos[LinkedPhase.Expression[Pos]],
                          begin: CharIndex,
                          end: CharIndex,
                          scope: UnifiedScope,
                          state: State,
                          expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], State) = {
    val (expectedParamTypes, expectedResultType) = expectedType match {
      case Some(Type.Function(pTypes, rType)) => (pTypes, Some(rType))
      case _ => (Vector.empty[ProperType[TypeId]], None)
    }

    case class ParamAcc(bindings: Vector[UnifiedScopeBinding],
                        attrParams: Vector[Attributed[TypedPhase.LambdaParameter[Attributed]]],
                        paramTypes: Vector[ProperType[TypeId]],
                        st: State)
    val pInitial = ParamAcc(Vector.empty, Vector.empty, Vector.empty, state)
    val pRes = params.zipWithIndex.foldLeft(pInitial) { case (acc, (p, idx)) =>
      val paramName = p.value.name.value match {
        case LinkedInfo.Local(_, _, n, _) => n
        case _ => ""
      }
      val (paramType, attrTyp, nextSt) = p.value.typ match {
        case Some(t) =>
          t.value match {
            case Right(tpe) => (tpe, Some(attrTypeIdent(Right(tpe), t.begin, t.end, tpe)), acc.st)
            case Left(err) =>
              val stWithErr = acc.st.addError(Pos(SemanticError.TypeResolution(err), t.begin, t.end))
              (CoreTypes.NothingT, Some(attrTypeIdent(Left(err), t.begin, t.end, CoreTypes.NothingT)), stWithErr)
          }
        case None =>
          val inferredType = expectedParamTypes.lift(idx).getOrElse(CoreTypes.AnyT)
          (inferredType, None, acc.st)
      }
      val typedInfo = TypedInfo.Local(0, idx, paramName, LocalBindingKind.Parameter, paramType)
      val attrName = attrIdent(typedInfo, p.value.name.begin, p.value.name.end, paramType)
      val attrParam = Attributed[TypedPhase.LambdaParameter[Attributed]](TypedPhase.LambdaParameter(attrName, attrTyp), p.begin, p.end, paramType)
      val binding = UnifiedScopeBinding(paramName, idx, LocalBindingKind.Parameter, Some(paramType))
      ParamAcc(acc.bindings :+ binding, acc.attrParams :+ attrParam, acc.paramTypes :+ paramType, nextSt)
    }
    val lambdaScope = scope.pushFrame(
      ScopeFrame(
        bindings = pRes.bindings,
        futureInBlock = Set.empty,
        disallowedSelfRefs = Set.empty
      )
    )
    val (bodyAttr, s1) = checkPosExpression(body, lambdaScope, pRes.st)
    val s2 = expectedResultType match {
      case Some(expRes) if expRes.isGround =>
        if (typeUniverse.hierarchy.isSubtype(bodyAttr.properType, expRes)) {
          s1
        } else {
          s1.addError(Pos(SemanticError.TypeMismatch(expRes, bodyAttr.properType), begin, end))
        }
      case _ =>
        s1
    }
    val fnType = Type.Function(pRes.paramTypes, bodyAttr.properType)
    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Lambda(pRes.attrParams, bodyAttr), begin, end, fnType)
    (attr, s2)
  }

  private def checkArgumentWithExpected(arg: Pos[LinkedPhase.Expression[Pos]],
                                        expectedType: Option[ProperType[TypeId]],
                                        scope: UnifiedScope,
                                        state: State): (Attributed[TypedPhase.Expression[Attributed]], State) = {
    arg.value match {
      case LinkedPhase.Lambda(params, body) =>
        checkLambda(params, body, arg.begin, arg.end, scope, state, expectedType)
      case _ =>
        checkPosExpression(arg, scope, state)
    }
  }

  private def checkInterpolatedString(interpolator: LinkedInterpolator,
                                      leading: Option[Pos[String]],
                                      segments: Vector[LinkedPhase.InterpolatorSegment[Pos]],
                                      begin: CharIndex,
                                      end: CharIndex,
                                      scope: UnifiedScope,
                                      state: State): (Attributed[TypedPhase.Expression[Attributed]], State) = {
    val s1 = interpolator match {
      case LinkedInterpolator.Error(err) => state.addError(Pos(err, begin, end))
      case _ => state
    }
    case class InterpAcc(attrSegments: Vector[TypedPhase.InterpolatorSegment[Attributed]], st: State)
    val interpInit = InterpAcc(Vector.empty, s1)
    val interpRes = segments.foldLeft(interpInit) { case (acc, seg) =>
      val (attrExpr, nextSt) = checkPosExpression(seg.expression, scope, acc.st)
      val attrTrailing = seg.trailing.map(p => Attributed(p.value, p.begin, p.end, CoreTypes.StringT))
      val attrFormat = seg.format.map(p => Attributed(p.value, p.begin, p.end, CoreTypes.StringT))
      InterpAcc(acc.attrSegments :+ TypedPhase.InterpolatorSegment(attrExpr, attrTrailing, attrFormat), nextSt)
    }
    val attrLeading = leading.map(p => Attributed(p.value, p.begin, p.end, CoreTypes.StringT))
    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.InterpolatedString(interpolator, attrLeading, interpRes.attrSegments),
      begin, end, interpolator.resultType)
    (attr, interpRes.st)
  }

  private def prepareTypeArgsAndSubs(candidates: Vector[NativeFunctionDefinition],
                                     typeArgs: Vector[Pos[LinkedPhase.TypeArgument[Pos]]],
                                     attrTypeArgs: Vector[Attributed[TypedPhase.TypeArgument[Attributed]]],
                                     isMethod: Boolean,
                                     begin: CharIndex,
                                     end: CharIndex,
                                     state: State): (Vector[NativeFunctionDefinition], Map[Type.Variable, ProperType[TypeId]], State) = {
    if (typeArgs.isEmpty) {
      (candidates, Map.empty[Type.Variable, ProperType[TypeId]], state)
    } else {
      val explicitTypes = attrTypeArgs.map(_.properType)
      val matchingCandidatesWithSubs = candidates.flatMap { c =>
        val typeParams = TypeUnification.extractTypeParameters(c, isMethod)
        if (typeParams.size == explicitTypes.size) {
          val subs = typeParams.zip(explicitTypes).toMap
          Some((c, subs))
        } else {
          None
        }
      }
      if (matchingCandidatesWithSubs.isEmpty && candidates.nonEmpty) {
        val expectedCount = TypeUnification.extractTypeParameters(candidates.head, isMethod).size
        val sErr = state.addError(Pos(SemanticError.TypeArgumentArityMismatch(expectedCount, explicitTypes.size), begin, end))
        (Vector.empty, Map.empty, sErr)
      } else {
        val filteredCandidates = matchingCandidatesWithSubs.map(_._1)
        val combinedSubs = matchingCandidatesWithSubs.map(_._2).foldLeft(Map.empty[Type.Variable, ProperType[TypeId]])(_ ++ _)
        (filteredCandidates, combinedSubs, state)
      }
    }
  }

  private def extractPatternType(pattern: Pos[LinkedPhase.Pattern[Pos]]): Option[ProperType[TypeId]] = pattern.value match {
    case LinkedPhase.Pattern.Typed(_, ascription) => ascription.value.toOption
    case _ => None
  }

  private def extractDesugaredPatternType(pattern: Pos[DesugaredPhase.Pattern[Pos]], scope: UnifiedScope): Option[ProperType[TypeId]] = pattern.value match {
    case DesugaredPhase.Pattern.Typed(_, ascription) =>
      linker.ascribeTypeIdent(ascription, scope).value.toOption
    case _ => None
  }

  private def checkCallInfix(left: Pos[LinkedPhase.Expression[Pos]],
                             operation: Pos[LinkedPhase.Ident],
                             typeArgs: Vector[Pos[LinkedPhase.TypeArgument[Pos]]],
                             right: Pos[LinkedPhase.Expression[Pos]],
                             begin: CharIndex,
                             end: CharIndex,
                             scope: UnifiedScope,
                             state: State,
                             expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], State) = {
    val (leftAttr, s1) = checkPosExpression(left, scope, state)
    val leftType = leftAttr.properType
    val (attrTypeArgs, sTypeArgs) = checkTypeArgs(typeArgs, s1)

    operation.value match {
      case LinkedInfo.MethodCandidates(nameStr, _, candidates) =>
        val (effectiveCandidates, explicitSubs, sCandidates) = prepareTypeArgsAndSubs(candidates, typeArgs, attrTypeArgs, isMethod = true, begin, end, sTypeArgs)
        if (effectiveCandidates.isEmpty && typeArgs.nonEmpty) {
          val (rightAttr, s2) = checkPosExpression(right, scope, sCandidates)
          val expectedCount = candidates.headOption.map(c => TypeUnification.extractTypeParameters(c, isMethod = true).size).getOrElse(0)
          val typedInfo = TypedInfo.Error(SemanticError.TypeArgumentArityMismatch(expectedCount, typeArgs.size))
          val attrOp = attrIdent(typedInfo, operation.begin, operation.end, CoreTypes.NothingT)
          val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, CoreTypes.NothingT)
          (attr, s2)
        } else {
          val applicableCandidates = {
            val filtered = effectiveCandidates.filter { c =>
              c.paramGroups.headOption.flatMap(_.params.headOption).exists { thisParam =>
                TypeUnification.unify(thisParam.typ, leftType, explicitSubs, Some(typeUniverse.hierarchy)).isDefined
              }
            }
            if (filtered.nonEmpty) filtered else effectiveCandidates
          }
          val initialSubs = applicableCandidates.foldLeft(explicitSubs) { (subsAcc, c) =>
            c.paramGroups.headOption.flatMap(_.params.headOption) match {
              case Some(thisParam) =>
                TypeUnification.unify(thisParam.typ, leftType, subsAcc, Some(typeUniverse.hierarchy)).getOrElse(subsAcc)
              case None =>
                subsAcc
            }
          }
          val candidateFormalTypes = applicableCandidates.foldLeft(Vector.empty[ProperType[TypeId]]) { (acc, c) =>
            c.paramGroups.headOption.flatMap(_.params.lift(1)).fold(acc) { formalParam =>
              acc :+ TypeUnification.instantiate(formalParam.typ, initialSubs)
            }
          }
          computeCandidateExpectedType(candidateFormalTypes, right) match {
            case CandidateExpectedTypeResult.DivergentConflict =>
              val (rightAttr, _) = checkPosExpression(right, scope, State.empty)
              val err = SemanticError.AmbiguousCall(nameStr, applicableCandidates.size)
              val s4 = sCandidates.addError(Pos(err, begin, end))
              val typedInfo = TypedInfo.Error(err)
              val attrOp = attrIdent(typedInfo, operation.begin, operation.end, CoreTypes.NothingT)
              val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, CoreTypes.NothingT)
              (attr, s4)

            case otherResult =>
              val expectedRightType = otherResult match {
                case CandidateExpectedTypeResult.Expected(expT) => Some(expT)
                case _ => None
              }
              val (rightAttr, s2) = checkArgumentWithExpected(right, expectedRightType, scope, sCandidates)
              val rightType = rightAttr.properType

              OverloadResolver.resolveMethodCall(typeUniverse, applicableCandidates, leftType, Vector(Vector(rightType)), explicitSubs, expectedType) match {
                case Right(fnDef) =>
                  val retType = fnDef.returnType.asInstanceOf[ProperType[TypeId]]
                  val s4 = s2.addContexts(fnDef.requireRuntimeContexts)
                  val typedInfo = TypedInfo.MethodCall(fnDef, retType)
                  val attrOp = attrIdent(typedInfo, operation.begin, operation.end, retType)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, retType)
                  (attr, s4)
                case Left(ResolutionError.NotFound) =>
                  val err = SemanticError.NoSuchMethod(leftType, nameStr, Vector(rightType))
                  val s4 = s2.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrOp = attrIdent(typedInfo, operation.begin, operation.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, CoreTypes.NothingT)
                  (attr, s4)
                case Left(ResolutionError.Ambiguous) =>
                  val err = SemanticError.AmbiguousCall(nameStr, applicableCandidates.size)
                  val s4 = s2.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrOp = attrIdent(typedInfo, operation.begin, operation.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, CoreTypes.NothingT)
                  (attr, s4)
                case Left(ResolutionError.UnresolvedTypeParameter(v)) =>
                  val err = SemanticError.UnresolvedTypeParameter(v)
                  val s4 = s2.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrOp = attrIdent(typedInfo, operation.begin, operation.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, CoreTypes.NothingT)
                  (attr, s4)
              }
          }
        }

      case LinkedInfo.StaticFunctionCandidates(nameStr, _, candidates) =>
        val (effectiveCandidates, explicitSubs, sCandidates) = prepareTypeArgsAndSubs(candidates, typeArgs, attrTypeArgs, isMethod = false, begin, end, sTypeArgs)
        if (effectiveCandidates.isEmpty && typeArgs.nonEmpty) {
          val (rightAttr, s2) = checkPosExpression(right, scope, sCandidates)
          val expectedCount = candidates.headOption.map(c => TypeUnification.extractTypeParameters(c, isMethod = false).size).getOrElse(0)
          val typedInfo = TypedInfo.Error(SemanticError.TypeArgumentArityMismatch(expectedCount, typeArgs.size))
          val attrOp = attrIdent(typedInfo, operation.begin, operation.end, CoreTypes.NothingT)
          val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, CoreTypes.NothingT)
          (attr, s2)
        } else {
          val initialSubs = effectiveCandidates.foldLeft(explicitSubs) { (subsAcc, c) =>
            c.paramGroups.headOption.flatMap(_.params.headOption) match {
              case Some(p0) =>
                TypeUnification.unify(p0.typ, leftType, subsAcc, Some(typeUniverse.hierarchy)).getOrElse(subsAcc)
              case None =>
                subsAcc
            }
          }
          val candidateFormalTypes = effectiveCandidates.foldLeft(Vector.empty[ProperType[TypeId]]) { (acc, c) =>
            c.paramGroups.headOption.flatMap(_.params.lift(1)).fold(acc) { formalParam =>
              acc :+ TypeUnification.instantiate(formalParam.typ, initialSubs)
            }
          }
          computeCandidateExpectedType(candidateFormalTypes, right) match {
            case CandidateExpectedTypeResult.DivergentConflict =>
              val (rightAttr, _) = checkPosExpression(right, scope, State.empty)
              val err = SemanticError.AmbiguousCall(nameStr, effectiveCandidates.size)
              val s4 = sCandidates.addError(Pos(err, begin, end))
              val typedInfo = TypedInfo.Error(err)
              val attrOp = attrIdent(typedInfo, operation.begin, operation.end, CoreTypes.NothingT)
              val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, CoreTypes.NothingT)
              (attr, s4)

            case otherResult =>
              val expectedRightType = otherResult match {
                case CandidateExpectedTypeResult.Expected(expT) => Some(expT)
                case _ => None
              }
              val (rightAttr, s2) = checkArgumentWithExpected(right, expectedRightType, scope, sCandidates)
              val rightType = rightAttr.properType

              OverloadResolver.resolveFunctionCall(typeUniverse, effectiveCandidates, Vector(Vector(leftType, rightType)), explicitSubs, expectedType) match {
                case Right(fnDef) =>
                  val retType = fnDef.returnType.asInstanceOf[ProperType[TypeId]]
                  val s4 = s2.addContexts(fnDef.requireRuntimeContexts)
                  val typedInfo = TypedInfo.StaticFunctionCall(fnDef, retType)
                  val attrOp = attrIdent(typedInfo, operation.begin, operation.end, retType)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, retType)
                  (attr, s4)
                case Left(ResolutionError.NotFound) =>
                  val err = SemanticError.NoSuchFunction(nameStr, Vector(leftType, rightType))
                  val s4 = s2.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrOp = attrIdent(typedInfo, operation.begin, operation.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, CoreTypes.NothingT)
                  (attr, s4)
                case Left(ResolutionError.Ambiguous) =>
                  val err = SemanticError.AmbiguousCall(nameStr, effectiveCandidates.size)
                  val s4 = s2.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrOp = attrIdent(typedInfo, operation.begin, operation.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, CoreTypes.NothingT)
                  (attr, s4)
                case Left(ResolutionError.UnresolvedTypeParameter(v)) =>
                  val err = SemanticError.UnresolvedTypeParameter(v)
                  val s4 = s2.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrOp = attrIdent(typedInfo, operation.begin, operation.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, CoreTypes.NothingT)
                  (attr, s4)
              }
          }
        }

      case LinkedInfo.Error(err) =>
        val (rightAttr, s2) = checkPosExpression(right, scope, s1)
        val s4 = s2.addError(Pos(err, operation.begin, operation.end))
        val typedInfo = TypedInfo.Error(err)
        val attrOp = attrIdent(typedInfo, operation.begin, operation.end, CoreTypes.NothingT)
        val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, CoreTypes.NothingT)
        (attr, s4)

      case other =>
        val (rightAttr, s2) = checkPosExpression(right, scope, s1)
        val err = SemanticError.UnknownIdentifier(other.toString)
        val s4 = s2.addError(Pos(err, operation.begin, operation.end))
        val typedInfo = TypedInfo.Error(err)
        val attrOp = attrIdent(typedInfo, operation.begin, operation.end, CoreTypes.NothingT)
        val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, CoreTypes.NothingT)
        (attr, s4)
    }
  }

  private def candidateMatchesSplat(candidate: NativeFunctionDefinition,
                                    args: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                    isMethod: Boolean): Boolean = {
    args.zipWithIndex.forall { case (g, groupIdx) =>
      if (g.value.splat.isDefined) {
        if (isMethod) {
          if (groupIdx == 0) {
            candidate.paramGroups.headOption.exists(_.variadic.isDefined)
          } else {
            candidate.paramGroups.lift(groupIdx).exists(_.variadic.isDefined)
          }
        } else {
          candidate.paramGroups.lift(groupIdx).exists(_.variadic.isDefined)
        }
      } else {
        true
      }
    }
  }

  private def checkCallStandard(target: Pos[LinkedPhase.Expression[Pos]],
                                typeArgs: Vector[Pos[LinkedPhase.TypeArgument[Pos]]],
                                args: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                begin: CharIndex,
                                end: CharIndex,
                                scope: UnifiedScope,
                                state: State,
                                expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], State) = {
    val (attrTypeArgs, s1) = checkTypeArgs(typeArgs, state)

    target.value match {
      case LinkedPhase.Reference(id) =>
        id.value match {
          case LinkedInfo.StaticFunctionCandidates(name, _, candidates) =>
            val (effectiveCandidates, explicitSubs, sCandidates) = prepareTypeArgsAndSubs(candidates, typeArgs, attrTypeArgs, isMethod = false, begin, end, s1)
            val splatCandidates = effectiveCandidates.filter(c => candidateMatchesSplat(c, args, isMethod = false))
            val (attrArgs, argTypes, s2, hadConflict) = checkArgumentGroupsWithCandidates(args, splatCandidates, isMethod = false, None, scope, sCandidates, explicitSubs, Some(name), Some((begin, end)))
            val flatArgTypes = argTypes.flatten
            if (hadConflict) {
              val err = SemanticError.AmbiguousCall(name, effectiveCandidates.size)
              val typedInfo = TypedInfo.Error(err)
              val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
              val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, CoreTypes.NothingT)
              val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
              (attr, s2)
            } else if (effectiveCandidates.isEmpty && typeArgs.nonEmpty) {
              val expectedCount = candidates.headOption.map(c => TypeUnification.extractTypeParameters(c, isMethod = false).size).getOrElse(0)
              val attrId = attrIdent(TypedInfo.Error(SemanticError.TypeArgumentArityMismatch(expectedCount, typeArgs.size)), id.begin, id.end, CoreTypes.NothingT)
              val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, CoreTypes.NothingT)
              val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
              (attr, s2)
            } else {
              OverloadResolver.resolveFunctionCall(typeUniverse, splatCandidates, argTypes, explicitSubs, expectedType) match {
                case Right(fnDef) =>
                  val retType = fnDef.returnType.asInstanceOf[ProperType[TypeId]]
                  val s3 = s2.addContexts(fnDef.requireRuntimeContexts)
                  val typedInfo = TypedInfo.StaticFunctionCall(fnDef, retType)
                  val attrId = attrIdent(typedInfo, id.begin, id.end, retType)
                  val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, retType)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, retType)
                  (attr, s3)
                case Left(ResolutionError.NotFound) =>
                  val err = SemanticError.NoSuchFunction(name, flatArgTypes)
                  val s3 = s2.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
                  val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                  (attr, s3)
                case Left(ResolutionError.Ambiguous) =>
                  val err = SemanticError.AmbiguousCall(name, effectiveCandidates.size)
                  val s3 = s2.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
                  val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                  (attr, s3)
                case Left(ResolutionError.UnresolvedTypeParameter(v)) =>
                  val err = SemanticError.UnresolvedTypeParameter(v)
                  val s3 = s2.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
                  val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                  (attr, s3)
              }
            }

          case LinkedInfo.MethodCandidates(name, _, candidates) =>
            val (effectiveCandidates, explicitSubs, sCandidates) = prepareTypeArgsAndSubs(candidates, typeArgs, attrTypeArgs, isMethod = false, begin, end, s1)
            val splatCandidates = effectiveCandidates.filter(c => candidateMatchesSplat(c, args, isMethod = false))
            val (attrArgs, argTypes, s2, hadConflict) = checkArgumentGroupsWithCandidates(args, splatCandidates, isMethod = false, None, scope, sCandidates, explicitSubs, Some(name), Some((begin, end)))
            val flatArgTypes = argTypes.flatten
            if (hadConflict) {
              val err = SemanticError.AmbiguousCall(name, effectiveCandidates.size)
              val typedInfo = TypedInfo.Error(err)
              val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
              val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, CoreTypes.NothingT)
              val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
              (attr, s2)
            } else if (effectiveCandidates.isEmpty && typeArgs.nonEmpty) {
              val expectedCount = candidates.headOption.map(c => TypeUnification.extractTypeParameters(c, isMethod = false).size).getOrElse(0)
              val attrId = attrIdent(TypedInfo.Error(SemanticError.TypeArgumentArityMismatch(expectedCount, typeArgs.size)), id.begin, id.end, CoreTypes.NothingT)
              val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, CoreTypes.NothingT)
              val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
              (attr, s2)
            } else {
              OverloadResolver.resolveFunctionCall(typeUniverse, splatCandidates, argTypes, explicitSubs, expectedType) match {
                case Right(fnDef) =>
                  val retType = fnDef.returnType.asInstanceOf[ProperType[TypeId]]
                  val s3 = s2.addContexts(fnDef.requireRuntimeContexts)
                  val typedInfo = TypedInfo.MethodCall(fnDef, retType)
                  val attrId = attrIdent(typedInfo, id.begin, id.end, retType)
                  val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, retType)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, retType)
                  (attr, s3)
                case Left(ResolutionError.NotFound) =>
                  val err = SemanticError.NoSuchFunction(name, flatArgTypes)
                  val s3 = s2.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
                  val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                  (attr, s3)
                case Left(ResolutionError.Ambiguous) =>
                  val err = SemanticError.AmbiguousCall(name, effectiveCandidates.size)
                  val s3 = s2.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
                  val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                  (attr, s3)
                case Left(ResolutionError.UnresolvedTypeParameter(v)) =>
                  val err = SemanticError.UnresolvedTypeParameter(v)
                  val s3 = s2.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
                  val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                  (attr, s3)
              }
            }

          case LinkedInfo.Local(depth, slot, name, kind) =>
            scope.lookup(name) match {
              case Some((foundDepth, binding)) =>
                val tpe = binding.tpe.fold[ProperType[TypeId]](CoreTypes.AnyT)(identity)
                val typedInfo = TypedInfo.Local(foundDepth, binding.slot, name, binding.kind, tpe)
                val attrId = attrIdent(typedInfo, id.begin, id.end, tpe)
                val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, tpe)
                tpe match {
                  case Type.Function(paramTypes, resultType) =>
                    val (attrArgs, argTypes, s2) = checkArgumentGroupsWithExpected(args, paramTypes, scope, s1)
                    val flatArgTypes = argTypes.flatten
                    val hasSplat = args.exists(_.value.splat.isDefined)
                    val s3 = if (hasSplat || paramTypes.size != flatArgTypes.size) {
                      s2.addError(Pos(SemanticError.NoSuchFunction(name, flatArgTypes), begin, end))
                    } else {
                      paramTypes.zip(flatArgTypes).foldLeft(s2) { case (accSt, (expected, actual)) =>
                        if (!typeUniverse.hierarchy.isSubtype(actual, expected)) {
                          accSt.addError(Pos(SemanticError.TypeMismatch(expected, actual), begin, end))
                        } else accSt
                      }
                    }
                    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, resultType)
                    (attr, s3)
                  case other =>
                    val (attrArgs, _, s2) = checkArgumentGroups(args, scope, s1)
                    val s3 = s2.addError(Pos(SemanticError.NotCallable(other), begin, end))
                    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                    (attr, s3)
                }
              case None =>
                val (attrArgs, _, s2) = checkArgumentGroups(args, scope, s1)
                val err = SemanticError.UnknownIdentifier(name)
                val s3 = s2.addError(Pos(err, id.begin, id.end))
                val typedInfo = TypedInfo.Error(err)
                val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
                val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, CoreTypes.NothingT)
                val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                (attr, s3)
            }

          case LinkedInfo.Error(err) =>
            val (attrArgs, _, s2) = checkArgumentGroups(args, scope, s1)
            val s3 = s2.addError(Pos(err, id.begin, id.end))
            val typedInfo = TypedInfo.Error(err)
            val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
            val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, CoreTypes.NothingT)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
            (attr, s3)

          case other =>
            val (attrArgs, _, s2) = checkArgumentGroups(args, scope, s1)
            val err = SemanticError.UnknownIdentifier(other.toString)
            val s3 = s2.addError(Pos(err, id.begin, id.end))
            val typedInfo = TypedInfo.Error(err)
            val attrId = attrIdent(typedInfo, id.begin, id.end, CoreTypes.NothingT)
            val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, CoreTypes.NothingT)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
            (attr, s3)
        }

      case LinkedPhase.Select(qualifier, nameIdent) =>
        val (qualAttr, sQual) = nameIdent.value match {
          case LinkedInfo.StaticFunctionCandidates(_, _, _) =>
            (attrNamespaceQualifier(qualifier), s1)
          case _ =>
            checkPosExpression(qualifier, scope, s1)
        }
        val qualType = qualAttr.properType
        nameIdent.value match {
          case LinkedInfo.MethodCandidates(nameStr, _, candidates) =>
            val (effectiveCandidates, explicitSubs, sCandidates) = prepareTypeArgsAndSubs(candidates, typeArgs, attrTypeArgs, isMethod = true, begin, end, sQual)
            val receiverCandidates = {
              val filtered = effectiveCandidates.filter { c =>
                c.paramGroups.headOption.flatMap(_.params.headOption).exists { thisParam =>
                  TypeUnification.unify(thisParam.typ, qualType, explicitSubs, Some(typeUniverse.hierarchy)).isDefined
                }
              }
              if (filtered.nonEmpty) filtered else effectiveCandidates
            }
            val splatCandidates = receiverCandidates.filter(c => candidateMatchesSplat(c, args, isMethod = true))
            val (attrArgs, argTypes, sArgs, hadConflict) = checkArgumentGroupsWithCandidates(args, splatCandidates, isMethod = true, Some(qualType), scope, sCandidates, explicitSubs, Some(nameStr), Some((begin, end)))
            val flatArgTypes = argTypes.flatten
            if (hadConflict) {
              val err = SemanticError.AmbiguousCall(nameStr, receiverCandidates.size)
              val typedInfo = TypedInfo.Error(err)
              val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
              val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
              val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
              (attr, sArgs)
            } else if (effectiveCandidates.isEmpty && typeArgs.nonEmpty) {
              val expectedCount = candidates.headOption.map(c => TypeUnification.extractTypeParameters(c, isMethod = true).size).getOrElse(0)
              val attrName = attrIdent(TypedInfo.Error(SemanticError.TypeArgumentArityMismatch(expectedCount, typeArgs.size)), nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
              val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
              val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
              (attr, sArgs)
            } else {
              OverloadResolver.resolveMethodCall(typeUniverse, splatCandidates, qualType, argTypes, explicitSubs, expectedType) match {
                case Right(fnDef) =>
                  val retType = fnDef.returnType.asInstanceOf[ProperType[TypeId]]
                  val sFinal = sArgs.addContexts(fnDef.requireRuntimeContexts)
                  val typedInfo = TypedInfo.MethodCall(fnDef, retType)
                  val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, retType)
                  val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, retType)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, retType)
                  (attr, sFinal)
                case Left(ResolutionError.NotFound) =>
                  val err = SemanticError.NoSuchMethod(qualType, nameStr, flatArgTypes)
                  val sFinal = sArgs.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
                  val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                  (attr, sFinal)
                case Left(ResolutionError.Ambiguous) =>
                  val err = SemanticError.AmbiguousCall(nameStr, receiverCandidates.size)
                  val sFinal = sArgs.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
                  val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                  (attr, sFinal)
                case Left(ResolutionError.UnresolvedTypeParameter(v)) =>
                  val err = SemanticError.UnresolvedTypeParameter(v)
                  val sFinal = sArgs.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
                  val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                  (attr, sFinal)
              }
            }

          case LinkedInfo.FieldSite(nameStr) =>
            val candidates = methodResolver.getMethodCandidates(qualType, Name(nameStr), SignatureQuery.empty)
            if (candidates.nonEmpty) {
              val (effectiveCandidates, explicitSubs, sCandidates) = prepareTypeArgsAndSubs(candidates.toVector, typeArgs, attrTypeArgs, isMethod = true, begin, end, sQual)
              val splatCandidates = effectiveCandidates.filter(c => candidateMatchesSplat(c, args, isMethod = true))
              val (attrArgs, argTypes, sArgs, hadConflict) = checkArgumentGroupsWithCandidates(args, splatCandidates, isMethod = true, Some(qualType), scope, sCandidates, explicitSubs, Some(nameStr), Some((begin, end)))
              val flatArgTypes = argTypes.flatten
              if (hadConflict) {
                val err = SemanticError.AmbiguousCall(nameStr, effectiveCandidates.size)
                val typedInfo = TypedInfo.Error(err)
                val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
                val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
                val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                (attr, sArgs)
              } else if (effectiveCandidates.isEmpty && typeArgs.nonEmpty) {
                val expectedCount = candidates.headOption.map(c => TypeUnification.extractTypeParameters(c, isMethod = true).size).getOrElse(0)
                val attrName = attrIdent(TypedInfo.Error(SemanticError.TypeArgumentArityMismatch(expectedCount, typeArgs.size)), nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
                val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
                val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                (attr, sArgs)
              } else {
                OverloadResolver.resolveMethodCall(typeUniverse, splatCandidates, qualType, argTypes, explicitSubs, expectedType) match {
                  case Right(fnDef) =>
                    val retType = fnDef.returnType.asInstanceOf[ProperType[TypeId]]
                    val sFinal = sArgs.addContexts(fnDef.requireRuntimeContexts)
                    val typedInfo = TypedInfo.MethodCall(fnDef, retType)
                    val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, retType)
                    val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, retType)
                    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, retType)
                    (attr, sFinal)
                  case Left(ResolutionError.NotFound) =>
                    val err = SemanticError.NoSuchMethod(qualType, nameStr, flatArgTypes)
                    val sFinal = sArgs.addError(Pos(err, begin, end))
                    val typedInfo = TypedInfo.Error(err)
                    val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
                    val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
                    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                    (attr, sFinal)
                  case Left(ResolutionError.Ambiguous) =>
                    val err = SemanticError.AmbiguousCall(nameStr, effectiveCandidates.size)
                    val sFinal = sArgs.addError(Pos(err, begin, end))
                    val typedInfo = TypedInfo.Error(err)
                    val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
                    val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
                    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                    (attr, sFinal)
                  case Left(ResolutionError.UnresolvedTypeParameter(v)) =>
                    val err = SemanticError.UnresolvedTypeParameter(v)
                    val sFinal = sArgs.addError(Pos(err, begin, end))
                    val typedInfo = TypedInfo.Error(err)
                    val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
                    val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
                    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                    (attr, sFinal)
                }
              }
            } else {
              val (attrArgs, argTypes, sArgs) = checkArgumentGroups(args, scope, sQual)
              val flatArgTypes = argTypes.flatten
              val err = SemanticError.NoSuchMethod(qualType, nameStr, flatArgTypes)
              val sFinal = sArgs.addError(Pos(err, begin, end))
              val typedInfo = TypedInfo.Error(err)
              val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
              val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
              val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
              (attr, sFinal)
            }

          case LinkedInfo.StaticFunctionCandidates(nameStr, _, candidates) =>
            val (effectiveCandidates, explicitSubs, sCandidates) = prepareTypeArgsAndSubs(candidates, typeArgs, attrTypeArgs, isMethod = false, begin, end, sQual)
            val splatCandidates = effectiveCandidates.filter(c => candidateMatchesSplat(c, args, isMethod = false))
            val (attrArgs, argTypes, sArgs, hadConflict) = checkArgumentGroupsWithCandidates(args, splatCandidates, isMethod = false, None, scope, sCandidates, explicitSubs, Some(nameStr), Some((begin, end)))
            val flatArgTypes = argTypes.flatten
            if (hadConflict) {
              val err = SemanticError.AmbiguousCall(nameStr, effectiveCandidates.size)
              val typedInfo = TypedInfo.Error(err)
              val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
              val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
              val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
              (attr, sArgs)
            } else if (effectiveCandidates.isEmpty && typeArgs.nonEmpty) {
              val expectedCount = candidates.headOption.map(c => TypeUnification.extractTypeParameters(c, isMethod = false).size).getOrElse(0)
              val attrName = attrIdent(TypedInfo.Error(SemanticError.TypeArgumentArityMismatch(expectedCount, typeArgs.size)), nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
              val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
              val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
              (attr, sArgs)
            } else {
              OverloadResolver.resolveFunctionCall(typeUniverse, splatCandidates, argTypes, explicitSubs, expectedType) match {
                case Right(fnDef) =>
                  val retType = fnDef.returnType.asInstanceOf[ProperType[TypeId]]
                  val sFinal = sArgs.addContexts(fnDef.requireRuntimeContexts)
                  val typedInfo = TypedInfo.StaticFunctionCall(fnDef, retType)
                  val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, retType)
                  val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, retType)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, retType)
                  (attr, sFinal)
                case Left(ResolutionError.NotFound) =>
                  val err = SemanticError.NoSuchFunction(nameStr, flatArgTypes)
                  val sFinal = sArgs.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
                  val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                  (attr, sFinal)
                case Left(ResolutionError.Ambiguous) =>
                  val err = SemanticError.AmbiguousCall(nameStr, effectiveCandidates.size)
                  val sFinal = sArgs.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
                  val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                  (attr, sFinal)
                case Left(ResolutionError.UnresolvedTypeParameter(v)) =>
                  val err = SemanticError.UnresolvedTypeParameter(v)
                  val sFinal = sArgs.addError(Pos(err, begin, end))
                  val typedInfo = TypedInfo.Error(err)
                  val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
                  val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
                  val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
                  (attr, sFinal)
              }
            }

          case LinkedInfo.Error(err) =>
            val (attrArgs, _, sArgs) = checkArgumentGroups(args, scope, sQual)
            val sFinal = sArgs.addError(Pos(err, nameIdent.begin, nameIdent.end))
            val typedInfo = TypedInfo.Error(err)
            val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
            val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
            (attr, sFinal)

          case other =>
            val (attrArgs, _, sArgs) = checkArgumentGroups(args, scope, sQual)
            val err = SemanticError.UnknownIdentifier(other.toString)
            val sFinal = sArgs.addError(Pos(err, nameIdent.begin, nameIdent.end))
            val typedInfo = TypedInfo.Error(err)
            val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, CoreTypes.NothingT)
            val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, CoreTypes.NothingT)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
            (attr, sFinal)
        }

      case other =>
        val (attrTarget, sTarget) = checkPosExpression(target, scope, s1)
        val targetType = attrTarget.properType
        targetType match {
          case Type.Function(paramTypes, resultType) =>
            val (attrArgs, argTypes, sArgs) = checkArgumentGroupsWithExpected(args, paramTypes, scope, sTarget)
            val flatArgTypes = argTypes.flatten
            val hasSplat = args.exists(_.value.splat.isDefined)
            val sFinal = if (hasSplat || paramTypes.size != flatArgTypes.size) {
              sArgs.addError(Pos(SemanticError.NoSuchFunction("<function>", flatArgTypes), begin, end))
            } else {
              paramTypes.zip(flatArgTypes).foldLeft(sArgs) { case (accSt, (expected, actual)) =>
                if (!typeUniverse.hierarchy.isSubtype(actual, expected)) {
                  accSt.addError(Pos(SemanticError.TypeMismatch(expected, actual), begin, end))
                } else accSt
              }
            }
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, resultType)
            (attr, sFinal)

          case nonCallable =>
            val (attrArgs, _, sArgs) = checkArgumentGroups(args, scope, sTarget)
            val sFinal = sArgs.addError(Pos(SemanticError.NotCallable(nonCallable), begin, end))
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
            (attr, sFinal)
        }
    }
  }

  private def extractPatternVarNames(pattern: Pos[DesugaredPhase.Pattern[Pos]]): Vector[String] =
    pattern.value match {
      case DesugaredPhase.Pattern.Identifier(name) =>
        Vector(name.value.name)
      case DesugaredPhase.Pattern.Wildcard() =>
        Vector.empty
      case DesugaredPhase.Pattern.Literal(_) =>
        Vector.empty
      case DesugaredPhase.Pattern.As(name, inner) =>
        name.value.name +: extractPatternVarNames(inner)
      case DesugaredPhase.Pattern.Typed(inner, _) =>
        extractPatternVarNames(inner)
      case DesugaredPhase.Pattern.Tuple(elements) =>
        elements.foldLeft(Vector.empty[String]) { (acc, elem) =>
          acc ++ extractPatternVarNames(elem)
        }
      case DesugaredPhase.Pattern.Product(_, args) =>
        args.foldLeft(Vector.empty[String]) { (acc, arg) =>
          acc ++ extractPatternVarNames(arg)
        }
      case DesugaredPhase.Pattern.Error(_) =>
        Vector.empty
    }

  private def declaredNamesIn(decl: Pos[DesugaredPhase.Declaration[Pos]]): Set[String] =
    decl.value match {
      case DesugaredPhase.Declaration.Val(pattern, _) =>
        extractPatternVarNames(pattern).toSet
      case DesugaredPhase.Declaration.LazyVal(pattern, _) =>
        extractPatternVarNames(pattern).toSet
      case DesugaredPhase.Declaration.Def(name, _, _, _) =>
        Set(name.value.name)
      case DesugaredPhase.Declaration.Error(_) =>
        Set.empty
    }

  private def allocatePatternBindings(varNames: Vector[String],
                                      scope: UnifiedScope,
                                      kind: LocalBindingKind,
                                      tpe: Option[ProperType[TypeId]]): (Vector[UnifiedScopeBinding], Map[String, UnifiedScopeBinding]) =
    varNames.foldLeft((Vector.empty[UnifiedScopeBinding], Map.empty[String, UnifiedScopeBinding])) {
      case ((bList, bMap), name) =>
        val isDuplicate = scope.lookup(name).exists(_._1 == 0) || bMap.contains(name)
        if (isDuplicate) {
          (bList, bMap)
        } else {
          val slot = scope.frames.headOption.fold(0)(_.slotCount) + bList.length
          val binding = UnifiedScopeBinding(name, slot, kind, tpe)
          (bList :+ binding, bMap + (name -> binding))
        }
    }

  private def checkInterleavedBlock(declarations: Vector[Pos[DesugaredPhase.Declaration[Pos]]],
                                    result: Pos[DesugaredPhase.Expression[Pos]],
                                    begin: CharIndex,
                                    end: CharIndex,
                                    scope: UnifiedScope,
                                    state: State,
                                    expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], State) = {
    val allFutureNames: Set[String] = declarations.foldLeft(Set.empty[String]) { (acc, d) =>
      acc ++ declaredNamesIn(d)
    }

    val blockScope = scope.pushFrame(
      ScopeFrame(
        bindings = Vector.empty,
        futureInBlock = allFutureNames,
        disallowedSelfRefs = Set.empty
      )
    )

    case class BlockAcc(currentScope: UnifiedScope,
                        attrDecls: Vector[Attributed[TypedPhase.Declaration[Attributed]]],
                        st: State)

    val initialAcc = BlockAcc(blockScope, Vector.empty, state)

    val blockRes = declarations.foldLeft(initialAcc) { (acc, decl) =>
      decl.value match {
        case DesugaredPhase.Declaration.Val(pattern, rhs) =>
          val varNames = extractPatternVarNames(pattern)
          val selfDisallowedScope = acc.currentScope.modifyCurrentFrame(f =>
            f.copy(
              futureInBlock = f.futureInBlock -- varNames,
              disallowedSelfRefs = f.disallowedSelfRefs ++ varNames
            )
          )
          val expectedRhsType = extractDesugaredPatternType(pattern, selfDisallowedScope)
          // 1. Link RHS against current scope (prior declarations have concrete types)
          val linkedRhs = linker.linkPosExpression(rhs, selfDisallowedScope)
          val (rhsAttr, s1) = checkPosExpression(linkedRhs, selfDisallowedScope, acc.st, expectedRhsType)
          val rhsType = rhsAttr.properType

          // 2. Disallow self-references in pattern, allocate bindings with known rhsType, link pattern
          val (newBindings, bindingMap) = allocatePatternBindings(varNames, acc.currentScope, LocalBindingKind.Val, Some(rhsType))
          val linkedPattern = linker.linkPattern(pattern, 0, bindingMap, selfDisallowedScope)

          // 3. Verify irrefutability and check pattern
          val irrefutableErrOpt = patternChecker.checkValPatternIrrefutable(linkedPattern, rhsType)
          val s2 = irrefutableErrOpt.fold(s1)(err => s1.addError(Pos(err, pattern.begin, pattern.end)))
          val (attrPattern, typedBindings, s3) = checkPattern(linkedPattern, rhsType, s2)

          // 4. Update scope with typed bindings and evict declared names from futureInBlock
          val nextScope = acc.currentScope.modifyCurrentFrame { f =>
            val updated = f.addBindings(typedBindings)
            updated.copy(futureInBlock = updated.futureInBlock -- varNames)
          }
          val attrDecl: Attributed[TypedPhase.Declaration[Attributed]] =
            Attributed[TypedPhase.Declaration[Attributed]](
              TypedPhase.Declaration.Val(attrPattern, rhsAttr),
              decl.begin,
              decl.end,
              CoreTypes.UnitT
            )
          BlockAcc(nextScope, acc.attrDecls :+ attrDecl, s3)

        case DesugaredPhase.Declaration.LazyVal(pattern, rhs) =>
          val varNames = extractPatternVarNames(pattern)
          val selfDisallowedScope = acc.currentScope.modifyCurrentFrame(f =>
            f.copy(
              futureInBlock = f.futureInBlock -- varNames,
              disallowedSelfRefs = f.disallowedSelfRefs ++ varNames
            )
          )
          val expectedRhsType = extractDesugaredPatternType(pattern, selfDisallowedScope)
          val linkedRhs = linker.linkPosExpression(rhs, selfDisallowedScope)
          val (rhsAttr, s1) = checkPosExpression(linkedRhs, selfDisallowedScope, acc.st, expectedRhsType)
          val rhsType = rhsAttr.properType

          val (newBindings, bindingMap) = allocatePatternBindings(varNames, acc.currentScope, LocalBindingKind.LazyVal, Some(rhsType))
          val linkedPattern = linker.linkPattern(pattern, 0, bindingMap, selfDisallowedScope)

          val irrefutableErrOpt = patternChecker.checkValPatternIrrefutable(linkedPattern, rhsType)
          val s2 = irrefutableErrOpt.fold(s1)(err => s1.addError(Pos(err, pattern.begin, pattern.end)))
          val (attrPattern, typedBindings, s3) = checkPattern(linkedPattern, rhsType, s2)

          val nextScope = acc.currentScope.modifyCurrentFrame { f =>
            val updated = f.addBindings(typedBindings)
            updated.copy(futureInBlock = updated.futureInBlock -- varNames)
          }
          val attrDecl: Attributed[TypedPhase.Declaration[Attributed]] =
            Attributed[TypedPhase.Declaration[Attributed]](
              TypedPhase.Declaration.LazyVal(attrPattern, rhsAttr),
              decl.begin,
              decl.end,
              CoreTypes.UnitT
            )
          BlockAcc(nextScope, acc.attrDecls :+ attrDecl, s3)

        case DesugaredPhase.Declaration.Def(name, paramGroups, returnType, body) =>
          val defName = name.value.name
          val isDuplicate = acc.currentScope.lookup(defName).exists(_._1 == 0)
          val defSlot = acc.currentScope.frames.headOption.fold(0)(_.slotCount)

          val selfDisallowedScope = acc.currentScope.modifyCurrentFrame(f =>
            f.copy(
              futureInBlock = f.futureInBlock - defName,
              disallowedSelfRefs = f.disallowedSelfRefs + defName
            )
          )
          val (paramBindings, linkedParamGroups) = linker.linkFormalParamGroups(paramGroups, selfDisallowedScope)
          val (attrParamGroups, typedParamBindings, paramTypes, s1) = checkFormalParamGroups(linkedParamGroups, selfDisallowedScope, acc.st)

          val defBodyScope = selfDisallowedScope.pushFrame(
            ScopeFrame(
              bindings = typedParamBindings,
              futureInBlock = Set.empty,
              disallowedSelfRefs = Set.empty
            )
          )
          val linkedBody = linker.linkPosExpression(body, defBodyScope)
          val (bodyAttr, s2) = checkPosExpression(linkedBody, defBodyScope, s1)
          val bodyType = bodyAttr.properType

          val (declaredRetTypeOpt, attrRetType, s3) = returnType match {
            case Some(rt) =>
              val linkedRt = linker.ascribeTypeIdent(rt, selfDisallowedScope)
              linkedRt.value match {
                case Right(tpe) =>
                  val isSub = typeUniverse.hierarchy.isSubtype(bodyType, tpe)
                  val sNext = if (isSub) {
                    s2
                  } else {
                    s2.addError(Pos(SemanticError.TypeMismatch(tpe, bodyType), body.begin, body.end))
                  }
                  (Some(tpe), Some(attrTypeIdent(Right(tpe), rt.begin, rt.end, tpe)), sNext)
                case Left(err) =>
                  val sNext = s2.addError(Pos(SemanticError.TypeResolution(err), rt.begin, rt.end))
                  (None, Some(attrTypeIdent(Left(err), rt.begin, rt.end, CoreTypes.NothingT)), sNext)
              }
            case None =>
              (None, None, s2)
          }

          val finalRetType = declaredRetTypeOpt.fold(bodyType)(identity)
          val fnType = Type.Function(paramTypes, finalRetType)
          val (typedInfo, s4) = if (isDuplicate) {
            (TypedInfo.Error(SemanticError.DuplicateDefinition(defName)), s3.addError(Pos(SemanticError.DuplicateDefinition(defName), name.begin, name.end)))
          } else {
            (TypedInfo.Local(0, defSlot, defName, LocalBindingKind.Def, fnType), s3)
          }
          val attrName = attrIdent(typedInfo, name.begin, name.end, fnType)
          val defBinding = UnifiedScopeBinding(defName, defSlot, LocalBindingKind.Def, Some(fnType))
          val nextScope = if (isDuplicate) {
            acc.currentScope.modifyCurrentFrame(f =>
              f.copy(
                futureInBlock = f.futureInBlock - defName,
                disallowedSelfRefs = f.disallowedSelfRefs - defName
              )
            )
          } else {
            acc.currentScope.modifyCurrentFrame(f => f.addBinding(defBinding))
          }

          val attrDecl: Attributed[TypedPhase.Declaration[Attributed]] =
            Attributed[TypedPhase.Declaration[Attributed]](
              TypedPhase.Declaration.Def(attrName, attrParamGroups, attrRetType, bodyAttr),
              decl.begin,
              decl.end,
              CoreTypes.UnitT
            )
          BlockAcc(nextScope, acc.attrDecls :+ attrDecl, s4)

        case DesugaredPhase.Declaration.Error(err) =>
          val attrDecl: Attributed[TypedPhase.Declaration[Attributed]] =
            Attributed[TypedPhase.Declaration[Attributed]](
              TypedPhase.Declaration.Error(err),
              decl.begin,
              decl.end,
              CoreTypes.UnitT
            )
          BlockAcc(acc.currentScope, acc.attrDecls :+ attrDecl, acc.st)
      }
    }

    // 5. Link and typecheck terminal result expression
    val linkedResult = linker.linkPosExpression(result, blockRes.currentScope)
    val (resultAttr, sFinal) = checkPosExpression(linkedResult, blockRes.currentScope, blockRes.st, expectedType)
    val attr = Attributed[TypedPhase.Expression[Attributed]](
      TypedPhase.Block(blockRes.attrDecls, resultAttr),
      begin,
      end,
      resultAttr.properType
    )
    (attr, sFinal)
  }

  private def checkBlock(declarations: Vector[Pos[LinkedPhase.Declaration[Pos]]],
                         result: Pos[LinkedPhase.Expression[Pos]],
                         begin: CharIndex,
                         end: CharIndex,
                         scope: UnifiedScope,
                         state: State,
                         expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], State) = {
    case class BlockAcc(currentScope: UnifiedScope,
                        attrDecls: Vector[Attributed[TypedPhase.Declaration[Attributed]]],
                        st: State)
    val blockInit = BlockAcc(scope.pushFrame(ScopeFrame.empty), Vector.empty, state)
    val blockRes = declarations.foldLeft(blockInit) { (acc, decl) =>
      decl.value match {
        case LinkedPhase.Declaration.Val(pattern, rhs) =>
          val expectedRhsType = extractPatternType(pattern)
          val (rhsAttr, s1) = checkPosExpression(rhs, acc.currentScope, acc.st, expectedRhsType)
          val rhsType = rhsAttr.properType
          val irrefutableErrOpt = patternChecker.checkValPatternIrrefutable(pattern, rhsType)
          val s2 = irrefutableErrOpt.fold(s1)(err => s1.addError(Pos(err, pattern.begin, pattern.end)))
          val (attrPattern, newBindings, s3) = checkPattern(pattern, rhsType, s2)
          val nextScope = acc.currentScope.modifyCurrentFrame(f => f.addBindings(newBindings))
          val attrDecl: Attributed[TypedPhase.Declaration[Attributed]] = Attributed[TypedPhase.Declaration[Attributed]](TypedPhase.Declaration.Val(attrPattern, rhsAttr), decl.begin, decl.end, CoreTypes.UnitT)
          BlockAcc(nextScope, acc.attrDecls :+ attrDecl, s3)

        case LinkedPhase.Declaration.LazyVal(pattern, rhs) =>
          val expectedRhsType = extractPatternType(pattern)
          val (rhsAttr, s1) = checkPosExpression(rhs, acc.currentScope, acc.st, expectedRhsType)
          val rhsType = rhsAttr.properType
          val irrefutableErrOpt = patternChecker.checkValPatternIrrefutable(pattern, rhsType)
          val s2 = irrefutableErrOpt.fold(s1)(err => s1.addError(Pos(err, pattern.begin, pattern.end)))
          val (attrPattern, newBindings, s3) = checkPattern(pattern, rhsType, s2)
          val nextScope = acc.currentScope.modifyCurrentFrame(f => f.addBindings(newBindings))
          val attrDecl: Attributed[TypedPhase.Declaration[Attributed]] = Attributed[TypedPhase.Declaration[Attributed]](TypedPhase.Declaration.LazyVal(attrPattern, rhsAttr), decl.begin, decl.end, CoreTypes.UnitT)
          BlockAcc(nextScope, acc.attrDecls :+ attrDecl, s3)

        case LinkedPhase.Declaration.Def(name, paramGroups, returnType, body) =>
          val (defSlot, defName, s0) = name.value match {
            case LinkedInfo.Local(_, slot, n, _) => (slot, n, acc.st)
            case LinkedInfo.Error(err) =>
              (acc.currentScope.frames.headOption.fold(0)(_.slotCount), "", acc.st.addError(Pos(err, name.begin, name.end)))
            case _ => (acc.currentScope.frames.headOption.fold(0)(_.slotCount), "", acc.st)
          }
          val (attrParamGroups, paramBindings, paramTypes, s1) = checkFormalParamGroups(paramGroups, acc.currentScope, s0)
          val defScope = acc.currentScope.pushFrame(
            ScopeFrame(
              bindings = paramBindings,
              futureInBlock = Set.empty,
              disallowedSelfRefs = Set.empty
            )
          )
          val (bodyAttr, s2) = checkPosExpression(body, defScope, s1)
          val bodyType = bodyAttr.properType
          val (declaredRetTypeOpt, attrRetType, s3) = returnType match {
            case Some(rt) =>
              rt.value match {
                case Right(tpe) =>
                  val isSub = typeUniverse.hierarchy.isSubtype(bodyType, tpe)
                  val sNext = if (isSub) s2 else s2.addError(Pos(SemanticError.TypeMismatch(tpe, bodyType), body.begin, body.end))
                  (Some(tpe), Some(attrTypeIdent(Right(tpe), rt.begin, rt.end, tpe)), sNext)
                case Left(err) =>
                  val sNext = s2.addError(Pos(SemanticError.TypeResolution(err), rt.begin, rt.end))
                  (None, Some(attrTypeIdent(Left(err), rt.begin, rt.end, CoreTypes.NothingT)), sNext)
              }
            case None =>
              (None, None, s2)
          }
          val finalRetType = declaredRetTypeOpt.getOrElse(bodyType)
          val fnType = Type.Function(paramTypes, finalRetType)
          val typedInfo = name.value match {
            case LinkedInfo.Error(err) => TypedInfo.Error(err)
            case _ => TypedInfo.Local(0, defSlot, defName, LocalBindingKind.Def, fnType)
          }
          val attrName = attrIdent(typedInfo, name.begin, name.end, fnType)
          val defBinding = UnifiedScopeBinding(defName, defSlot, LocalBindingKind.Def, Some(fnType))
          val nextScope = name.value match {
            case LinkedInfo.Error(_) => acc.currentScope
            case _ => acc.currentScope.modifyCurrentFrame(f => f.addBinding(defBinding))
          }
          val attrDecl: Attributed[TypedPhase.Declaration[Attributed]] = Attributed[TypedPhase.Declaration[Attributed]](TypedPhase.Declaration.Def(attrName, attrParamGroups, attrRetType, bodyAttr), decl.begin, decl.end, CoreTypes.UnitT)
          BlockAcc(nextScope, acc.attrDecls :+ attrDecl, s3)

        case LinkedPhase.Declaration.Error(err) =>
          val attrDecl: Attributed[TypedPhase.Declaration[Attributed]] = Attributed[TypedPhase.Declaration[Attributed]](TypedPhase.Declaration.Error(err), decl.begin, decl.end, CoreTypes.UnitT)
          BlockAcc(acc.currentScope, acc.attrDecls :+ attrDecl, acc.st)
      }
    }
    val (resultAttr, sFinal) = checkPosExpression(result, blockRes.currentScope, blockRes.st, expectedType)
    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Block(blockRes.attrDecls, resultAttr), begin, end, resultAttr.properType)
    (attr, sFinal)
  }

  private def checkMatch(expression: Pos[LinkedPhase.Expression[Pos]],
                         cases: Vector[Pos[LinkedPhase.Case[Pos]]],
                         begin: CharIndex,
                         end: CharIndex,
                         scope: UnifiedScope,
                         state: State,
                         expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], State) = {
    val (scrutAttr, s1) = checkPosExpression(expression, scope, state)
    val scrutType = scrutAttr.properType
    val patternAnalysisResult = patternChecker.analyzeMatchExhaustiveness(scrutType, cases)
    val s2 = s1.addErrors(patternAnalysisResult.diagnostics)

    case class CaseAcc(attrCases: Vector[Attributed[TypedPhase.Case[Attributed]]],
                       bodyTypes: Vector[ProperType[TypeId]],
                       st: State)
    val caseInit = CaseAcc(Vector.empty, Vector.empty, s2)
    val caseRes = cases.foldLeft(caseInit) { (acc, c) =>
      val (attrPattern, patternBindings, sNext1) = checkPattern(c.value.pattern, scrutType, acc.st)
      val caseScope = scope.pushFrame(
        ScopeFrame(
          bindings = patternBindings,
          futureInBlock = Set.empty,
          disallowedSelfRefs = Set.empty
        )
      )
      val (attrGuard, sNext2) = c.value.guard match {
        case Some(g) =>
          val (gAttr, gSt) = checkPosExpression(g, caseScope, sNext1)
          val isBool = typeUniverse.hierarchy.isSubtype(gAttr.properType, CoreTypes.BooleanT)
          val gSt2 = if (isBool) gSt else gSt.addError(Pos(SemanticError.ConditionNotBoolean(gAttr.properType), g.begin, g.end))
          (Some(gAttr), gSt2)
        case None =>
          (None, sNext1)
      }
      val (bodyAttr, sNext3) = checkPosExpression(c.value.body, caseScope, sNext2, expectedType)
      val attrCase = Attributed[TypedPhase.Case[Attributed]](TypedPhase.Case(attrPattern, attrGuard, bodyAttr), c.begin, c.end, bodyAttr.properType)
      CaseAcc(acc.attrCases :+ attrCase, acc.bodyTypes :+ bodyAttr.properType, sNext3)
    }

    val matchType = if (caseRes.bodyTypes.nonEmpty) {
      caseRes.bodyTypes.tail.foldLeft(caseRes.bodyTypes.head) { (acc, t) =>
        typeUniverse.hierarchy.leastUpperBound(acc, t).asInstanceOf[ProperType[TypeId]]
      }
    } else {
      CoreTypes.NothingT
    }
    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Match(scrutAttr, caseRes.attrCases), begin, end, matchType)
    (attr, caseRes.st)
  }

  private def checkPattern(pattern: Pos[LinkedPhase.Pattern[Pos]],
                           targetType: ProperType[TypeId],
                           state: State): (Attributed[TypedPhase.Pattern[Attributed]], Vector[UnifiedScopeBinding], State) = {
    patternChecker.typePattern(pattern, targetType) match {
      case Right(bindingsMap) =>
        checkPatternNode(pattern, bindingsMap, targetType, state)
      case Left(err) =>
        val s1 = state.addError(Pos(err, pattern.begin, pattern.end))
        checkPatternNode(pattern, Map.empty, targetType, s1)
    }
  }

  private def checkPatternNode(pattern: Pos[LinkedPhase.Pattern[Pos]],
                               bindingsMap: Map[String, ProperType[TypeId]],
                               fallbackType: ProperType[TypeId],
                               state: State): (Attributed[TypedPhase.Pattern[Attributed]], Vector[UnifiedScopeBinding], State) = {
    pattern.value match {
      case LinkedPhase.Pattern.Identifier(name) =>
        name.value match {
          case LinkedInfo.Local(depth, slot, n, kind) =>
            val tpe = bindingsMap.getOrElse(n, fallbackType)
            val typedInfo = TypedInfo.Local(depth, slot, n, kind, tpe)
            val attrName = attrIdent(typedInfo, name.begin, name.end, tpe)
            val binding = UnifiedScopeBinding(n, slot, kind, Some(tpe))
            val attrPat = Attributed[TypedPhase.Pattern[Attributed]](TypedPhase.Pattern.Identifier(attrName), pattern.begin, pattern.end, tpe)
            (attrPat, Vector(binding), state)
          case LinkedInfo.Error(err) =>
            val s1 = state.addError(Pos(err, name.begin, name.end))
            val typedInfo = TypedInfo.Error(err)
            val attrName = attrIdent(typedInfo, name.begin, name.end, CoreTypes.NothingT)
            val attrPat = Attributed[TypedPhase.Pattern[Attributed]](TypedPhase.Pattern.Identifier(attrName), pattern.begin, pattern.end, CoreTypes.NothingT)
            (attrPat, Vector.empty, s1)
          case other =>
            val err = SemanticError.UnknownIdentifier(other.toString)
            val s1 = state.addError(Pos(err, name.begin, name.end))
            val typedInfo = TypedInfo.Error(err)
            val attrName = attrIdent(typedInfo, name.begin, name.end, CoreTypes.NothingT)
            val attrPat = Attributed[TypedPhase.Pattern[Attributed]](TypedPhase.Pattern.Identifier(attrName), pattern.begin, pattern.end, CoreTypes.NothingT)
            (attrPat, Vector.empty, s1)
        }

      case LinkedPhase.Pattern.Wildcard() =>
        val attrPat = Attributed[TypedPhase.Pattern[Attributed]](TypedPhase.Pattern.Wildcard[Attributed](), pattern.begin, pattern.end, fallbackType)
        (attrPat, Vector.empty, state)

      case LinkedPhase.Pattern.Literal(value) =>
        val (attrLit, s1) = checkLiteral(value.value, value.begin, value.end, state)
        val attrPat = Attributed[TypedPhase.Pattern[Attributed]](TypedPhase.Pattern.Literal(attrLit), pattern.begin, pattern.end, attrLit.properType)
        (attrPat, Vector.empty, s1)

      case LinkedPhase.Pattern.As(name, inner) =>
        val (attrInner, innerBindings, s1) = checkPatternNode(inner, bindingsMap, fallbackType, state)
        val (attrName, nameBinding, s2) = name.value match {
          case LinkedInfo.Local(depth, slot, n, kind) =>
            val tpe = bindingsMap.getOrElse(n, fallbackType)
            val typedInfo = TypedInfo.Local(depth, slot, n, kind, tpe)
            val aName = attrIdent(typedInfo, name.begin, name.end, tpe)
            val binding = UnifiedScopeBinding(n, slot, kind, Some(tpe))
            (aName, Some(binding), s1)
          case LinkedInfo.Error(err) =>
            val sNext = s1.addError(Pos(err, name.begin, name.end))
            val typedInfo = TypedInfo.Error(err)
            val aName = attrIdent(typedInfo, name.begin, name.end, CoreTypes.NothingT)
            (aName, None, sNext)
          case other =>
            val err = SemanticError.UnknownIdentifier(other.toString)
            val sNext = s1.addError(Pos(err, name.begin, name.end))
            val typedInfo = TypedInfo.Error(err)
            val aName = attrIdent(typedInfo, name.begin, name.end, CoreTypes.NothingT)
            (aName, None, sNext)
        }
        val allBindings = nameBinding.fold(innerBindings)(b => innerBindings :+ b)
        val attrPat = Attributed[TypedPhase.Pattern[Attributed]](TypedPhase.Pattern.As(attrName, attrInner), pattern.begin, pattern.end, fallbackType)
        (attrPat, allBindings, s2)

      case LinkedPhase.Pattern.Typed(inner, ascription) =>
        val (ascribedType, attrAscription, s1) = ascription.value match {
          case Right(tpe) => (tpe, attrTypeIdent(Right(tpe), ascription.begin, ascription.end, tpe), state)
          case Left(err) =>
            val sErr = state.addError(Pos(SemanticError.TypeResolution(err), ascription.begin, ascription.end))
            (fallbackType, attrTypeIdent(Left(err), ascription.begin, ascription.end, CoreTypes.NothingT), sErr)
        }
        val (attrInner, innerBindings, s2) = checkPatternNode(inner, bindingsMap, ascribedType, s1)
        val attrPat = Attributed[TypedPhase.Pattern[Attributed]](TypedPhase.Pattern.Typed(attrInner, attrAscription), pattern.begin, pattern.end, ascribedType)
        (attrPat, innerBindings, s2)

      case LinkedPhase.Pattern.Tuple(elements) =>
        case class PatTupleAcc(attrElems: Vector[Attributed[TypedPhase.Pattern[Attributed]]],
                               bindings: Vector[UnifiedScopeBinding],
                               types: Vector[ProperType[TypeId]],
                               st: State)
        val (elemExpectedTypes, hasExpected) = fallbackType match {
          case Type.Tuple(elems) if elems.size == elements.size => (elems.toVector, true)
          case _ => (Vector.fill(elements.size)(CoreTypes.AnyT), false)
        }
        val initial = PatTupleAcc(Vector.empty, Vector.empty, Vector.empty, state)
        val res = elements.zipWithIndex.foldLeft(initial) { case (acc, (el, idx)) =>
          val expectedElemType = if (hasExpected) elemExpectedTypes(idx) else CoreTypes.AnyT
          val (attrEl, elBindings, nextSt) = checkPatternNode(el, bindingsMap, expectedElemType, acc.st)
          PatTupleAcc(acc.attrElems :+ attrEl, acc.bindings ++ elBindings, acc.types :+ attrEl.properType, nextSt)
        }
        val tupType = if (res.types.size >= 2) VectorTwoPlus.tryFrom(res.types).fold[ProperType[TypeId]](CoreTypes.UnitT)(Type.Tuple(_)) else CoreTypes.UnitT
        val attrPat = Attributed[TypedPhase.Pattern[Attributed]](TypedPhase.Pattern.Tuple(res.attrElems), pattern.begin, pattern.end, tupType)
        (attrPat, res.bindings, res.st)

      case LinkedPhase.Pattern.Product(typeId, args) =>
        val resolvedProduct = patternChecker.productType(typeId.value, fallbackType)
        val (prodType, attrTypeId, s1) = resolvedProduct match {
          case Some(pType) =>
            (pType, attrTypeIdent(Right(pType), typeId.begin, typeId.end, pType), state)
          case None =>
            typeId.value match {
              case Right(tpe) => (tpe, attrTypeIdent(Right(tpe), typeId.begin, typeId.end, tpe), state)
              case Left(err) =>
                val sErr = state.addError(Pos(SemanticError.TypeResolution(err), typeId.begin, typeId.end))
                (fallbackType, attrTypeIdent(Left(err), typeId.begin, typeId.end, CoreTypes.NothingT), sErr)
            }
        }
        val expectedFieldTypes = patternChecker.productFieldTypes(prodType).getOrElse(Vector.fill(args.size)(CoreTypes.AnyT))
        case class PatProdAcc(attrArgs: Vector[Attributed[TypedPhase.Pattern[Attributed]]],
                              bindings: Vector[UnifiedScopeBinding],
                              st: State)
        val prodInit = PatProdAcc(Vector.empty, Vector.empty, s1)
        val prodRes = args.zipWithIndex.foldLeft(prodInit) { case (acc, (arg, idx)) =>
          val expectedArgType = expectedFieldTypes.lift(idx).getOrElse(CoreTypes.AnyT)
          val (attrArg, argBindings, nextSt) = checkPatternNode(arg, bindingsMap, expectedArgType, acc.st)
          PatProdAcc(acc.attrArgs :+ attrArg, acc.bindings ++ argBindings, nextSt)
        }
        val attrPat = Attributed[TypedPhase.Pattern[Attributed]](TypedPhase.Pattern.Product(attrTypeId, prodRes.attrArgs), pattern.begin, pattern.end, prodType)
        (attrPat, prodRes.bindings, prodRes.st)

      case LinkedPhase.Pattern.Error(err) =>
        val attrPat = Attributed[TypedPhase.Pattern[Attributed]](TypedPhase.Pattern.Error[Attributed](err), pattern.begin, pattern.end, CoreTypes.NothingT)
        (attrPat, Vector.empty, state)
    }
  }

  private def checkFormalParamGroups(groups: Vector[Pos[LinkedPhase.FormalParameterGroup[Pos]]],
                                     scope: UnifiedScope,
                                     state: State): (Vector[Attributed[TypedPhase.FormalParameterGroup[Attributed]]], Vector[UnifiedScopeBinding], Vector[ProperType[TypeId]], State) = {
    case class GroupAcc(attrGroups: Vector[Attributed[TypedPhase.FormalParameterGroup[Attributed]]],
                        bindings: Vector[UnifiedScopeBinding],
                        types: Vector[ProperType[TypeId]],
                        st: State)
    val initial = GroupAcc(Vector.empty, Vector.empty, Vector.empty, state)
    val res = groups.foldLeft(initial) { (acc, group) =>
      case class ParamAcc(attrParams: Vector[Attributed[TypedPhase.FormalParameter[Attributed]]],
                          bindings: Vector[UnifiedScopeBinding],
                          types: Vector[ProperType[TypeId]],
                          st: State)
      val pInit = ParamAcc(Vector.empty, Vector.empty, Vector.empty, acc.st)
      val pRes = group.value.parameters.foldLeft(pInit) { (pAcc, p) =>
        val (slot, pName) = p.value.name.value match {
          case LinkedInfo.Local(_, s, n, _) => (s, n)
          case _ => (acc.bindings.size + pAcc.bindings.size, "")
        }
        val (pType, attrTyp, st1) = p.value.typ.value match {
          case Right(tpe) => (tpe, attrTypeIdent(Right(tpe), p.value.typ.begin, p.value.typ.end, tpe), pAcc.st)
          case Left(err) =>
            val sErr = pAcc.st.addError(Pos(SemanticError.TypeResolution(err), p.value.typ.begin, p.value.typ.end))
            (CoreTypes.NothingT, attrTypeIdent(Left(err), p.value.typ.begin, p.value.typ.end, CoreTypes.NothingT), sErr)
        }
        val (attrDefault, st2) = p.value.default match {
          case Some(d) =>
            val (dAttr, dSt) = checkPosExpression(d, scope, st1)
            val isSub = typeUniverse.hierarchy.isSubtype(dAttr.properType, pType)
            val dSt2 = if (isSub) dSt else dSt.addError(Pos(SemanticError.TypeMismatch(pType, dAttr.properType), d.begin, d.end))
            (Some(dAttr), dSt2)
          case None =>
            (None, st1)
        }
        val typedInfo = TypedInfo.Local(0, slot, pName, LocalBindingKind.Parameter, pType)
        val attrName = attrIdent(typedInfo, p.value.name.begin, p.value.name.end, pType)
        val attrParam = Attributed[TypedPhase.FormalParameter[Attributed]](TypedPhase.FormalParameter(attrName, attrTyp, attrDefault, p.value.callByName), p.begin, p.end, pType)
        val binding = UnifiedScopeBinding(pName, slot, LocalBindingKind.Parameter, Some(pType))
        ParamAcc(pAcc.attrParams :+ attrParam, pAcc.bindings :+ binding, pAcc.types :+ pType, st2)
      }

      val (attrVariadic, vBinding, vType, st3) = group.value.variadic match {
        case Some(v) =>
          val (vSlot, vName) = v.value.name.value match {
            case LinkedInfo.Local(_, s, n, _) => (s, n)
            case _ => (acc.bindings.size + pRes.bindings.size, "")
          }
          val (vType, attrTyp, stVar) = v.value.typ.value match {
            case Right(tpe) => (tpe, attrTypeIdent(Right(tpe), v.value.typ.begin, v.value.typ.end, tpe), pRes.st)
            case Left(err) =>
              val sErr = pRes.st.addError(Pos(SemanticError.TypeResolution(err), v.value.typ.begin, v.value.typ.end))
              (CoreTypes.NothingT, attrTypeIdent(Left(err), v.value.typ.begin, v.value.typ.end, CoreTypes.NothingT), sErr)
          }
          val typedInfo = TypedInfo.Local(0, vSlot, vName, LocalBindingKind.Parameter, vType)
          val attrName = attrIdent(typedInfo, v.value.name.begin, v.value.name.end, vType)
          val attrVar = Attributed[TypedPhase.FormalParameter[Attributed]](TypedPhase.FormalParameter(attrName, attrTyp, None, v.value.callByName), v.begin, v.end, vType)
          val binding = UnifiedScopeBinding(vName, vSlot, LocalBindingKind.Parameter, Some(vType))
          (Some(attrVar), Some(binding), Some(vType), stVar)
        case None =>
          (None, None, None, pRes.st)
      }

      val attrGroup = Attributed[TypedPhase.FormalParameterGroup[Attributed]](TypedPhase.FormalParameterGroup(pRes.attrParams, attrVariadic), group.begin, group.end, CoreTypes.UnitT)
      val allBindings = acc.bindings ++ pRes.bindings ++ vBinding.toVector
      val allTypes = acc.types ++ pRes.types ++ vType.toVector
      GroupAcc(acc.attrGroups :+ attrGroup, allBindings, allTypes, st3)
    }

    (res.attrGroups, res.bindings, res.types, res.st)
  }

  private def checkTypeArgs(typeArgs: Vector[Pos[LinkedPhase.TypeArgument[Pos]]],
                            state: State): (Vector[Attributed[TypedPhase.TypeArgument[Attributed]]], State) = {
    case class TypeArgsAcc(attrs: Vector[Attributed[TypedPhase.TypeArgument[Attributed]]], st: State)
    val res = typeArgs.foldLeft(TypeArgsAcc(Vector.empty, state)) { (acc, ta) =>
      val (attrTyp, tpe, nextSt) = ta.value.typ.value match {
        case Right(t) => (attrTypeIdent(Right(t), ta.value.typ.begin, ta.value.typ.end, t), t, acc.st)
        case Left(err) =>
          val sErr = acc.st.addError(Pos(SemanticError.TypeResolution(err), ta.value.typ.begin, ta.value.typ.end))
          (attrTypeIdent(Left(err), ta.value.typ.begin, ta.value.typ.end, CoreTypes.NothingT), CoreTypes.NothingT, sErr)
      }
      TypeArgsAcc(acc.attrs :+ Attributed[TypedPhase.TypeArgument[Attributed]](TypedPhase.TypeArgument(attrTyp), ta.begin, ta.end, tpe), nextSt)
    }
    (res.attrs, res.st)
  }

  private val seqConstructor: Option[Type.Constructor[TypeId]] =
    typeUniverse.nameIndex.get(Packages.scalettaCollection.qualify(StandardTypes.names.SeqT)) match {
      case Some(c: Type.Constructor[TypeId]) => Some(c)
      case _ => None
    }

  private def isSeq(t: Type[TypeId]): Boolean = t match {
    case Type.Constructor(name, _) =>
      seqConstructor.exists(_.name == name)
    case _ => false
  }

  private def extractCollectionElementType(tpe: ProperType[TypeId]): Option[ProperType[TypeId]] = {
    def extractFrom(t: Type[TypeId]): Option[ProperType[TypeId]] = t match {
      case Type.Applied(c, args) if args.nonEmpty && isSeq(c) =>
        args.head.value match {
          case p: ProperType[TypeId] => Some(p)
          case _ => None
        }
      case _ => None
    }

    extractFrom(tpe).orElse {
      typeUniverse.hierarchy.allAncestors(tpe).foldLeft(Option.empty[ProperType[TypeId]]) { (found, anc) =>
        found.orElse(extractFrom(anc))
      }
    }
  }

  private def checkArgumentGroups(groups: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                  scope: UnifiedScope,
                                  state: State): (Vector[Attributed[TypedPhase.ArgumentGroup[Attributed]]], Vector[Vector[ProperType[TypeId]]], State) = {
    case class GroupsAcc(attrGroups: Vector[Attributed[TypedPhase.ArgumentGroup[Attributed]]],
                         groupTypes: Vector[Vector[ProperType[TypeId]]],
                         st: State)
    val initial = GroupsAcc(Vector.empty, Vector.empty, state)
    val res = groups.foldLeft(initial) { (acc, group) =>
      case class ArgGroupAcc(attrArgs: Vector[Attributed[TypedPhase.Argument[Attributed]]],
                             argTypes: Vector[ProperType[TypeId]],
                             st: State)
      val groupInit = ArgGroupAcc(Vector.empty, Vector.empty, acc.st)
      val groupRes = group.value.arguments.foldLeft(groupInit) { (gAcc, arg) =>
        val (attrVal, nextSt) = checkPosExpression(arg.value.value, scope, gAcc.st)
        val attrName = arg.value.name.map { n =>
          attrIdent(TypedInfo.FieldAccess(n.value.toString, attrVal.properType), n.begin, n.end, attrVal.properType)
        }
        val attrArg = Attributed[TypedPhase.Argument[Attributed]](TypedPhase.Argument(attrVal, attrName), arg.begin, arg.end, attrVal.properType)
        ArgGroupAcc(gAcc.attrArgs :+ attrArg, gAcc.argTypes :+ attrVal.properType, nextSt)
      }
      val (attrSplat, splatElemType, finalSt) = group.value.splat match {
        case Some(splat) =>
          val (attrVal, nextSt) = checkPosExpression(splat.value.value, scope, groupRes.st)
          val attrName = splat.value.name.map { n =>
            attrIdent(TypedInfo.FieldAccess(n.value.toString, attrVal.properType), n.begin, n.end, attrVal.properType)
          }
          val attrSplatArg = Attributed[TypedPhase.Argument[Attributed]](TypedPhase.Argument(attrVal, attrName), splat.begin, splat.end, attrVal.properType)
          extractCollectionElementType(attrVal.properType) match {
            case Some(elemType) =>
              (Some(attrSplatArg), Some(elemType), nextSt)
            case None =>
              val errSt = nextSt.addError(Pos(SemanticError.SplatNonCollection(attrVal.properType), splat.begin, splat.end))
              (Some(attrSplatArg), Some(CoreTypes.NothingT), errSt)
          }
        case None =>
          (None, None, groupRes.st)
      }
      val allGroupTypes = splatElemType.fold(groupRes.argTypes)(elem => groupRes.argTypes :+ elem)
      val attrGroup = Attributed[TypedPhase.ArgumentGroup[Attributed]](TypedPhase.ArgumentGroup(groupRes.attrArgs, attrSplat), group.begin, group.end, CoreTypes.UnitT)
      GroupsAcc(acc.attrGroups :+ attrGroup, acc.groupTypes :+ allGroupTypes, finalSt)
    }
    (res.attrGroups, res.groupTypes, res.st)
  }

  private def checkArgumentGroupsWithExpected(groups: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                              expectedParamTypes: Vector[ProperType[TypeId]],
                                              scope: UnifiedScope,
                                              state: State): (Vector[Attributed[TypedPhase.ArgumentGroup[Attributed]]], Vector[Vector[ProperType[TypeId]]], State) = {
    case class GroupsAcc(attrGroups: Vector[Attributed[TypedPhase.ArgumentGroup[Attributed]]],
                         groupTypes: Vector[Vector[ProperType[TypeId]]],
                         st: State)
    val initial = GroupsAcc(Vector.empty, Vector.empty, state)
    val res = groups.zipWithIndex.foldLeft(initial) { case (acc, (group, groupIdx)) =>
      case class ArgGroupAcc(attrArgs: Vector[Attributed[TypedPhase.Argument[Attributed]]],
                             argTypes: Vector[ProperType[TypeId]],
                             st: State)
      val groupInit = ArgGroupAcc(Vector.empty, Vector.empty, acc.st)
      val groupRes = group.value.arguments.zipWithIndex.foldLeft(groupInit) { case (gAcc, (arg, argIdx)) =>
        val expType = if (groupIdx == 0) expectedParamTypes.lift(argIdx) else None
        val (attrVal, nextSt) = checkArgumentWithExpected(arg.value.value, expType, scope, gAcc.st)
        val attrName = arg.value.name.map { n =>
          attrIdent(TypedInfo.FieldAccess(n.value.toString, attrVal.properType), n.begin, n.end, attrVal.properType)
        }
        val attrArg = Attributed[TypedPhase.Argument[Attributed]](TypedPhase.Argument(attrVal, attrName), arg.begin, arg.end, attrVal.properType)
        ArgGroupAcc(gAcc.attrArgs :+ attrArg, gAcc.argTypes :+ attrVal.properType, nextSt)
      }
      val (attrSplat, splatElemType, finalSt) = group.value.splat match {
        case Some(splat) =>
          val (attrVal, nextSt) = checkPosExpression(splat.value.value, scope, groupRes.st)
          val attrName = splat.value.name.map { n =>
            attrIdent(TypedInfo.FieldAccess(n.value.toString, attrVal.properType), n.begin, n.end, attrVal.properType)
          }
          val attrSplatArg = Attributed[TypedPhase.Argument[Attributed]](TypedPhase.Argument(attrVal, attrName), splat.begin, splat.end, attrVal.properType)
          extractCollectionElementType(attrVal.properType) match {
            case Some(elemType) =>
              (Some(attrSplatArg), Some(elemType), nextSt)
            case None =>
              val errSt = nextSt.addError(Pos(SemanticError.SplatNonCollection(attrVal.properType), splat.begin, splat.end))
              (Some(attrSplatArg), Some(CoreTypes.NothingT), errSt)
          }
        case None =>
          (None, None, groupRes.st)
      }
      val allGroupTypes = splatElemType.fold(groupRes.argTypes)(elem => groupRes.argTypes :+ elem)
      val attrGroup = Attributed[TypedPhase.ArgumentGroup[Attributed]](TypedPhase.ArgumentGroup(groupRes.attrArgs, attrSplat), group.begin, group.end, CoreTypes.UnitT)
      GroupsAcc(acc.attrGroups :+ attrGroup, acc.groupTypes :+ allGroupTypes, finalSt)
    }
    (res.attrGroups, res.groupTypes, res.st)
  }

  private def isUnascribedLambda(expr: Pos[LinkedPhase.Expression[Pos]]): Boolean =
    expr.value match {
      case LinkedPhase.Lambda(params, _) =>
        params.exists(_.value.typ.isEmpty)
      case _ =>
        false
    }

  private def computeCandidateExpectedType(candidateFormalTypes: Vector[ProperType[TypeId]],
                                           argExpr: Pos[LinkedPhase.Expression[Pos]]): CandidateExpectedTypeResult = {
    if (candidateFormalTypes.isEmpty) {
      CandidateExpectedTypeResult.None
    } else {
      val allFunctionsOpt: Option[Vector[Type.Function[TypeId]]] =
        candidateFormalTypes.foldLeft(Option(Vector.empty[Type.Function[TypeId]])) { (accOpt, t) =>
          accOpt.flatMap { vec =>
            t match {
              case f: Type.Function[TypeId] => Some(vec :+ f)
              case _ => None
            }
          }
        }

      allFunctionsOpt match {
        case Some(funcs) =>
          val firstArity = funcs.head.parameters.size
          if (funcs.forall(_.parameters.size == firstArity)) {
            val paramsMatch = (0 until firstArity).forall { j =>
              val p0 = funcs.head.parameters(j)
              funcs.forall(f => f.parameters(j) == p0)
            }
            if (paramsMatch) {
              val commonParams = funcs.head.parameters
              val r0 = funcs.head.result
              val returnTypesMatch = r0.isGround && funcs.forall(f => f.result == r0)
              val expectedResult = if (returnTypesMatch) r0 else Type.variable(0)
              val expectedFunctionType = Type.Function(commonParams, expectedResult)
              CandidateExpectedTypeResult.Expected(expectedFunctionType)
            } else {
              if (isUnascribedLambda(argExpr)) {
                CandidateExpectedTypeResult.DivergentConflict
              } else {
                CandidateExpectedTypeResult.None
              }
            }
          } else {
            if (isUnascribedLambda(argExpr)) {
              CandidateExpectedTypeResult.DivergentConflict
            } else {
              CandidateExpectedTypeResult.None
            }
          }

        case None =>
          val allIdentical = candidateFormalTypes.forall(_ == candidateFormalTypes.head)
          if (allIdentical) {
            CandidateExpectedTypeResult.Expected(candidateFormalTypes.head)
          } else {
            if (isUnascribedLambda(argExpr)) {
              CandidateExpectedTypeResult.DivergentConflict
            } else {
              CandidateExpectedTypeResult.None
            }
          }
      }
    }
  }

  private def checkArgumentGroupsWithCandidates(groups: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                                candidates: Vector[NativeFunctionDefinition],
                                                isMethod: Boolean,
                                                receiverType: Option[ProperType[TypeId]],
                                                scope: UnifiedScope,
                                                state: State,
                                                explicitSubs: Map[Type.Variable, ProperType[TypeId]] = Map.empty,
                                                callName: Option[String] = None,
                                                callPos: Option[(CharIndex, CharIndex)] = None): (Vector[Attributed[TypedPhase.ArgumentGroup[Attributed]]], Vector[Vector[ProperType[TypeId]]], State, Boolean) = {
    val applicableCandidates = receiverType match {
      case Some(recv) if isMethod =>
        val filtered = candidates.filter { c =>
          c.paramGroups.headOption.flatMap(_.params.headOption).exists { thisParam =>
            TypeUnification.unify(thisParam.typ, recv, explicitSubs, Some(typeUniverse.hierarchy)).isDefined
          }
        }
        if (filtered.nonEmpty) filtered else candidates
      case _ =>
        candidates
    }
    val receiverSubs: Map[Type.Variable, ProperType[TypeId]] = receiverType match {
      case Some(recv) if isMethod =>
        applicableCandidates.foldLeft(Map.empty[Type.Variable, ProperType[TypeId]]) { (subsAcc, c) =>
          c.paramGroups.headOption.flatMap(_.params.headOption) match {
            case Some(thisParam) =>
              TypeUnification.unify(thisParam.typ, recv, subsAcc, Some(typeUniverse.hierarchy)).getOrElse(subsAcc)
            case None =>
              subsAcc
          }
        }
      case _ =>
        Map.empty
    }
    val initialSubs: Map[Type.Variable, ProperType[TypeId]] = explicitSubs ++ receiverSubs

    def getFormalParamType(candidate: NativeFunctionDefinition,
                           groupIdx: Int,
                           argIdx: Int): Option[Type[TypeId]] = {
      if (isMethod) {
        if (groupIdx == 0) {
          candidate.paramGroups.headOption.flatMap { g =>
            val methodArgs = g.params.drop(1)
            methodArgs.lift(argIdx).map(_.typ).orElse(g.variadic.map(_.typ))
          }
        } else {
          candidate.paramGroups.lift(groupIdx).flatMap { g =>
            g.params.lift(argIdx).map(_.typ).orElse(g.variadic.map(_.typ))
          }
        }
      } else {
        candidate.paramGroups.lift(groupIdx).flatMap { g =>
          g.params.lift(argIdx).map(_.typ).orElse(g.variadic.map(_.typ))
        }
      }
    }

    def getFormalGroup(candidate: NativeFunctionDefinition,
                       groupIdx: Int): Option[(Vector[FormalParameter], Option[VariadicParameter])] = {
      if (isMethod) {
        if (groupIdx == 0) {
          candidate.paramGroups.headOption.map(g => (g.params.drop(1), g.variadic))
        } else {
          candidate.paramGroups.lift(groupIdx).map(g => (g.params, g.variadic))
        }
      } else {
        candidate.paramGroups.lift(groupIdx).map(g => (g.params, g.variadic))
      }
    }

    final case class GroupsAcc(attrGroups: Vector[Attributed[TypedPhase.ArgumentGroup[Attributed]]],
                               groupTypes: Vector[Vector[ProperType[TypeId]]],
                               subs: Map[Type.Variable, ProperType[TypeId]],
                               st: State,
                               hadConflict: Boolean)

    val initial = GroupsAcc(Vector.empty, Vector.empty, initialSubs, state, hadConflict = false)

    val res = groups.zipWithIndex.foldLeft(initial) { case (acc, (group, groupIdx)) =>
      val candidateFormalGroups = applicableCandidates.foldLeft(Vector.empty[(Vector[FormalParameter], Option[VariadicParameter])]) { (cAcc, c) =>
        getFormalGroup(c, groupIdx).fold(cAcc)(cAcc :+ _)
      }

      val pass1Subs = if (candidateFormalGroups.nonEmpty) {
        val fixedSubs = group.value.arguments.zipWithIndex.foldLeft(acc.subs) { case (currentSubs, (arg, argIdx)) =>
          val formalTypesAtIdx = candidateFormalGroups.foldLeft(Vector.empty[Type[TypeId]]) { (tAcc, fg) =>
            fg._1.lift(argIdx).fold(tAcc)(param => tAcc :+ param.typ)
          }
          if (formalTypesAtIdx.nonEmpty && formalTypesAtIdx.forall(_ == formalTypesAtIdx.head)) {
            arg.value.value.value match {
              case LinkedPhase.Lambda(_, _) =>
                currentSubs
              case _ =>
                val (attrVal, _) = checkPosExpression(arg.value.value, scope, acc.st)
                val specializedFormal = TypeUnification.instantiate(formalTypesAtIdx.head, currentSubs)
                TypeUnification.unify(specializedFormal, attrVal.properType, currentSubs, Some(typeUniverse.hierarchy)).getOrElse(currentSubs)
            }
          } else {
            currentSubs
          }
        }

        val varTypes = candidateFormalGroups.foldLeft(Vector.empty[Type[TypeId]]) { (tAcc, fg) =>
          fg._2.fold(tAcc)(v => tAcc :+ v.typ)
        }

        if (varTypes.nonEmpty && varTypes.forall(_ == varTypes.head)) {
          val minFixed = candidateFormalGroups.map(_._1.size).min
          val varArgTypes = group.value.arguments.zipWithIndex.foldLeft(Vector.empty[ProperType[TypeId]]) { case (accTypes, (arg, argIdx)) =>
            if (argIdx >= minFixed) {
              arg.value.value.value match {
                case LinkedPhase.Lambda(_, _) =>
                  accTypes
                case _ =>
                  val (attrVal, _) = checkPosExpression(arg.value.value, scope, acc.st)
                  accTypes :+ attrVal.properType
              }
            } else {
              accTypes
            }
          }
          val splatElemType = group.value.splat.flatMap { splat =>
            val (attrVal, _) = checkPosExpression(splat.value.value, scope, acc.st)
            extractCollectionElementType(attrVal.properType)
          }
          val allVarTypes = splatElemType.fold(varArgTypes)(elem => varArgTypes :+ elem)
          if (allVarTypes.nonEmpty) {
            val varLub = typeUniverse.hierarchy.lub(allVarTypes)
            val specializedFormal = TypeUnification.instantiate(varTypes.head, fixedSubs)
            TypeUnification.unify(specializedFormal, varLub, fixedSubs, Some(typeUniverse.hierarchy)).getOrElse(fixedSubs)
          } else {
            fixedSubs
          }
        } else {
          fixedSubs
        }
      } else {
        acc.subs
      }

      final case class ArgGroupAcc(attrArgs: Vector[Attributed[TypedPhase.Argument[Attributed]]],
                                   argTypes: Vector[ProperType[TypeId]],
                                   subs: Map[Type.Variable, ProperType[TypeId]],
                                   st: State,
                                   hadConflict: Boolean)

      val groupInit = ArgGroupAcc(Vector.empty, Vector.empty, pass1Subs, acc.st, hadConflict = false)

      val groupRes = group.value.arguments.zipWithIndex.foldLeft(groupInit) { case (gAcc, (arg, argIdx)) =>
        val candidateFormalTypes = applicableCandidates.foldLeft(Vector.empty[ProperType[TypeId]]) { (cAcc, c) =>
          getFormalParamType(c, groupIdx, argIdx).fold(cAcc) { formalType =>
            cAcc :+ TypeUnification.instantiate(formalType, gAcc.subs)
          }
        }
        val expectedResult = computeCandidateExpectedType(candidateFormalTypes, arg.value.value)
        val (expectedType, isConflict) = expectedResult match {
          case CandidateExpectedTypeResult.Expected(t) => (Some(t), false)
          case CandidateExpectedTypeResult.None => (None, false)
          case CandidateExpectedTypeResult.DivergentConflict => (None, true)
        }

        val (attrVal, nextSt) = if (isConflict) {
          val (rawAttr, _) = checkPosExpression(arg.value.value, scope, State.empty)
          val err = SemanticError.AmbiguousCall(callName.getOrElse(""), applicableCandidates.size)
          val (errBegin, errEnd) = callPos.getOrElse((arg.begin, arg.end))
          (rawAttr, gAcc.st.addError(Pos(err, errBegin, errEnd)))
        } else {
          checkArgumentWithExpected(arg.value.value, expectedType, scope, gAcc.st)
        }

        val nextSubs = candidateFormalTypes.headOption match {
          case Some(formalType) =>
            TypeUnification.unify(formalType, attrVal.properType, gAcc.subs, Some(typeUniverse.hierarchy)).getOrElse(gAcc.subs)
          case None =>
            gAcc.subs
        }
        val attrName = arg.value.name.map { n =>
          attrIdent(TypedInfo.FieldAccess(n.value.toString, attrVal.properType), n.begin, n.end, attrVal.properType)
        }
        val attrArg = Attributed[TypedPhase.Argument[Attributed]](TypedPhase.Argument(attrVal, attrName), arg.begin, arg.end, attrVal.properType)
        ArgGroupAcc(gAcc.attrArgs :+ attrArg, gAcc.argTypes :+ attrVal.properType, nextSubs, nextSt, gAcc.hadConflict || isConflict)
      }

      val (attrSplat, splatElemType, finalSubs, finalSt) = group.value.splat match {
        case Some(splat) =>
          val splatIdx = group.value.arguments.size
          val (attrVal, nextSt) = checkPosExpression(splat.value.value, scope, groupRes.st)
          val attrName = splat.value.name.map { n =>
            attrIdent(TypedInfo.FieldAccess(n.value.toString, attrVal.properType), n.begin, n.end, attrVal.properType)
          }
          val attrSplatArg = Attributed[TypedPhase.Argument[Attributed]](TypedPhase.Argument(attrVal, attrName), splat.begin, splat.end, attrVal.properType)
          extractCollectionElementType(attrVal.properType) match {
            case Some(elemType) =>
              val candidateFormalTypes = applicableCandidates.foldLeft(Vector.empty[ProperType[TypeId]]) { (cAcc, c) =>
                getFormalParamType(c, groupIdx, splatIdx).fold(cAcc) { formalType =>
                  cAcc :+ TypeUnification.instantiate(formalType, groupRes.subs)
                }
              }
              val nextSubs = candidateFormalTypes.headOption match {
                case Some(formalType) =>
                  TypeUnification.unify(formalType, elemType, groupRes.subs, Some(typeUniverse.hierarchy)).getOrElse(groupRes.subs)
                case None =>
                  groupRes.subs
              }
              (Some(attrSplatArg), Some(elemType), nextSubs, nextSt)
            case None =>
              val errSt = nextSt.addError(Pos(SemanticError.SplatNonCollection(attrVal.properType), splat.begin, splat.end))
              (Some(attrSplatArg), Some(CoreTypes.NothingT), groupRes.subs, errSt)
          }
        case None =>
          (None, None, groupRes.subs, groupRes.st)
      }

      val allGroupTypes = splatElemType.fold(groupRes.argTypes)(elem => groupRes.argTypes :+ elem)
      val attrGroup = Attributed[TypedPhase.ArgumentGroup[Attributed]](TypedPhase.ArgumentGroup(groupRes.attrArgs, attrSplat), group.begin, group.end, CoreTypes.UnitT)
      GroupsAcc(acc.attrGroups :+ attrGroup, acc.groupTypes :+ allGroupTypes, finalSubs, finalSt, acc.hadConflict || groupRes.hadConflict)
    }

    (res.attrGroups, res.groupTypes, res.st, res.hadConflict)
  }
}

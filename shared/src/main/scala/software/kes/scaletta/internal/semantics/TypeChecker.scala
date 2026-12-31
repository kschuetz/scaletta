package software.kes.scaletta.internal.semantics

import software.kes.scaletta.api._
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.builtins.{MethodResolver, OverloadResolver, ResolutionError}
import software.kes.scaletta.internal.interpolators.LinkedInterpolator
import software.kes.scaletta.internal.library.standard.StandardTypes
import software.kes.scaletta.internal.reporting.{CharIndex, Pos}
import software.kes.scaletta.internal.runtime.CoreTypes
import software.kes.scaletta.internal.semantics.SemanticHelpers._
import software.kes.scaletta.internal.symbols.SignatureQuery
import software.kes.scaletta.internal.types.TypeUniverse
import software.kes.scaletta.util.VectorTwoPlus

object TypeChecker {
  def create(typeUniverse: TypeUniverse,
             methodResolver: MethodResolver,
             linker: Linker): TypeChecker =
    new TypeChecker(typeUniverse, methodResolver, linker)

  def create(universe: software.kes.scaletta.internal.Universe,
             importScope: ImportScope = ImportScope.default): TypeChecker =
    new TypeChecker(universe.typeUniverse, universe, Linker.create(universe, importScope))
}

final class TypeChecker private(typeUniverse: TypeUniverse,
                                methodResolver: MethodResolver,
                                linker: Linker) {

  private val seqConstructor: Option[Type.Constructor[TypeId]] =
    typeUniverse.nameIndex.get(Packages.scalettaCollection.qualify(StandardTypes.names.SeqT)) match {
      case Some(c: Type.Constructor[TypeId]) => Some(c)
      case _ => None
    }

  private val patternChecker: PatternChecker = new PatternChecker(typeUniverse)

  private val callChecker: CallChecker = new CallChecker(
    typeUniverse,
    methodResolver,
    seqConstructor,
    (expr, scope, st, expT) => checkPosExpression(expr, scope, st, expT)
  )

  private val blockChecker: BlockChecker = new BlockChecker(
    typeUniverse,
    linker,
    patternChecker,
    seqConstructor,
    (expr, scope, st, expT) => checkPosExpression(expr, scope, st, expT),
    (pat, targetT, st) => checkPattern(pat, targetT, st)
  )

  def typeCheck(input: Pos[LinkedPhase.Expression[Pos]],
                initialScope: UnifiedScope = UnifiedScope.empty): TypeCheckingResult = {
    val (attr, state) = checkPosExpression(input, initialScope, TypeCheckerState.empty)
    TypeCheckingResult(attr, state.errors, state.requiredContexts)
  }

  def typeCheck(input: LinkedPhase.Expression[Pos]): TypeCheckingResult =
    typeCheck(Pos(input, CharIndex(0), CharIndex(0)))

  def typeCheckDesugared(input: Pos[DesugaredPhase.Expression[Pos]],
                         initialScope: UnifiedScope = UnifiedScope.empty): TypeCheckingResult = {
    input.value match {
      case DesugaredPhase.Block(declarations, result) =>
        val (attr, state) = blockChecker.checkInterleavedBlock(declarations, result, input.begin, input.end, initialScope, TypeCheckerState.empty)
        TypeCheckingResult(attr, state.errors, state.requiredContexts)
      case _ =>
        val linked = linker.linkPosExpression(input, initialScope)
        val (attr, state) = checkPosExpression(linked, initialScope, TypeCheckerState.empty)
        TypeCheckingResult(attr, state.errors, state.requiredContexts)
    }
  }

  def typeCheckDesugared(input: DesugaredPhase.Expression[Pos]): TypeCheckingResult =
    typeCheckDesugared(Pos(input, CharIndex(0), CharIndex(0)))

  private def checkPosExpression(posExpr: Pos[LinkedPhase.Expression[Pos]],
                                 scope: UnifiedScope,
                                 state: TypeCheckerState,
                                 expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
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
        checkTuple(elements, posExpr.begin, posExpr.end, scope, state, expectedType)

      case LinkedPhase.Conditional(condition, thenBranch, elseBranch) =>
        checkConditional(condition, thenBranch, elseBranch, posExpr.begin, posExpr.end, scope, state, expectedType)

      case LinkedPhase.Lambda(params, body) =>
        checkLambda(params, body, posExpr.begin, posExpr.end, scope, state, expectedType)

      case LinkedPhase.InterpolatedString(interpolator, initial, segments) =>
        checkInterpolatedString(interpolator, initial, segments, posExpr.begin, posExpr.end, scope, state)

      case LinkedPhase.Call.Infix(left, operation, typeArgs, right) =>
        callChecker.checkCallInfix(left, operation, typeArgs, right, posExpr.begin, posExpr.end, scope, state, expectedType)

      case LinkedPhase.Call.Standard(target, typeArgs, args) =>
        callChecker.checkCallStandard(target, typeArgs, args, posExpr.begin, posExpr.end, scope, state, expectedType)

      case LinkedPhase.Block(declarations, result) =>
        blockChecker.checkBlock(declarations, result, posExpr.begin, posExpr.end, scope, state, expectedType)

      case LinkedPhase.Match(expression, cases) =>
        checkMatch(expression, cases, posExpr.begin, posExpr.end, scope, state, expectedType)
    }
  }

  private def checkLiteral(lit: LinkedPhase.Literal[Pos],
                           begin: CharIndex,
                           end: CharIndex,
                           state: TypeCheckerState): (Attributed[TypedPhase.Literal[Attributed]], TypeCheckerState) = {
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
                             state: TypeCheckerState,
                             expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    id.value match {
      case LinkedInfo.Local(depth, slot, name, kind) =>
        scope.lookup(name) match {
          case Some((foundDepth, binding)) =>
            val boundType = binding.tpe.fold[ProperType[TypeId]](CoreTypes.AnyT)(identity)
            val typedInfo = binding.errorOpt.fold[TypedInfo](TypedInfo.Local(foundDepth, binding.slot, name, binding.kind, boundType))(TypedInfo.Error)
            val attrId = attrIdent(typedInfo, id.begin, id.end, boundType)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, boundType)
            (attr, state)
          case None =>
            val (attrId, s1) = reportErrorIdent(SemanticError.UnknownIdentifier(name), id.begin, id.end, state)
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
            val s1 = state.addContexts(fnDef.requiredContexts)
            val typedInfo = TypedInfo.StaticFunctionCall(fnDef, retType)
            val attrId = attrIdent(typedInfo, id.begin, id.end, retType)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, retType)
            (attr, s1)
          case Left(resError) =>
            val err = toSemanticError(resError, name, Vector.empty, candidateCount = candidates.size)
            val (attrId, s1) = reportErrorIdent(err, id.begin, id.end, state)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, CoreTypes.NothingT)
            (attr, s1)
        }

      case LinkedInfo.MethodCandidates(name, _, candidates) =>
        OverloadResolver.resolveFunctionCall(typeUniverse, candidates, Vector.empty, Map.empty, expectedType) match {
          case Right(fnDef) =>
            val retType = fnDef.returnType.asInstanceOf[ProperType[TypeId]]
            val s1 = state.addContexts(fnDef.requiredContexts)
            val typedInfo = TypedInfo.MethodCall(fnDef, retType)
            val attrId = attrIdent(typedInfo, id.begin, id.end, retType)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, retType)
            (attr, s1)
          case Left(resError) =>
            val err = toSemanticError(resError, name, Vector.empty, candidateCount = candidates.size)
            val (attrId, s1) = reportErrorIdent(err, id.begin, id.end, state)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, CoreTypes.NothingT)
            (attr, s1)
        }

      case LinkedInfo.AmbiguousName(name, candidateCount) =>
        val (attrId, s1) = reportErrorIdent(SemanticError.AmbiguousCall(name, candidateCount), id.begin, id.end, state)
        val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, CoreTypes.NothingT)
        (attr, s1)

      case LinkedInfo.FieldSite(name) =>
        val (attrId, s1) = reportErrorIdent(SemanticError.UnknownIdentifier(name), id.begin, id.end, state)
        val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, CoreTypes.NothingT)
        (attr, s1)

      case LinkedInfo.Error(err) =>
        val (attrId, s1) = reportErrorIdent(err, id.begin, id.end, state)
        val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), begin, end, CoreTypes.NothingT)
        (attr, s1)
    }
  }

  private def checkSelect(qualifier: Pos[LinkedPhase.Expression[Pos]],
                          name: Pos[LinkedPhase.Ident],
                          begin: CharIndex,
                          end: CharIndex,
                          scope: UnifiedScope,
                          state: TypeCheckerState,
                          expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    name.value match {
      case LinkedInfo.StaticFunctionCandidates(nameStr, _, candidates) =>
        val qualAttr = attrNamespaceQualifier(qualifier)
        val s1 = state
        OverloadResolver.resolveFunctionCall(typeUniverse, candidates, Vector.empty, Map.empty, expectedType) match {
          case Right(fnDef) =>
            val retType = fnDef.returnType.asInstanceOf[ProperType[TypeId]]
            val s2 = s1.addContexts(fnDef.requiredContexts)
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
        errorFromExpression(qualAttr) match {
          case Some(err) =>
            val typedInfo = TypedInfo.Error(err)
            val attrName = attrIdent(typedInfo, name.begin, name.end, CoreTypes.NothingT)
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), begin, end, CoreTypes.NothingT)
            (attr, s1)
          case None =>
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
                        val s2 = s1.addContexts(fnDef.requiredContexts)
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
                    val s2 = s1.addContexts(fnDef.requiredContexts)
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
  }

  private def checkTyped(expression: Pos[LinkedPhase.Expression[Pos]],
                         ascription: Pos[LinkedPhase.TypeIdent[Pos]],
                         begin: CharIndex,
                         end: CharIndex,
                         scope: UnifiedScope,
                         state: TypeCheckerState): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    val targetTypeOpt = ascription.value.toOption
    val (exprAttr, s1) = checkPosExpression(expression, scope, state, targetTypeOpt)
    val exprType = exprAttr.properType
    val (targetType, attrAscription, s2) = checkTypeIdent(ascription, s1)
    val s3 = ascription.value match {
      case Right(tpe) =>
        val isSub = typeUniverse.hierarchy.isSubtype(exprType, tpe)
        if (isSub) s2 else s2.addError(Pos(SemanticError.TypeMismatch(tpe, exprType), expression.begin, expression.end))
      case Left(_) => s2
    }
    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Typed(exprAttr, attrAscription), begin, end, targetType)
    (attr, s3)
  }

  private def checkTuple(elements: Vector[Pos[LinkedPhase.Expression[Pos]]],
                         begin: CharIndex,
                         end: CharIndex,
                         scope: UnifiedScope,
                         state: TypeCheckerState,
                         expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    val expectedElementTypes: Vector[Option[ProperType[TypeId]]] = expectedType match {
      case Some(Type.Tuple(elemTypes)) if elemTypes.length == elements.length =>
        elemTypes.toVector.map(Some(_))
      case _ =>
        Vector.fill(elements.length)(None)
    }
    case class TupleAcc(attrs: Vector[Attributed[TypedPhase.Expression[Attributed]]], st: TypeCheckerState)
    val initial = TupleAcc(Vector.empty, state)
    val res = elements.zipWithIndex.foldLeft(initial) { (acc, pair) =>
      val (el, idx) = pair
      val expElemType = expectedElementTypes.lift(idx).flatten
      val (attrEl, nextSt) = checkPosExpression(el, scope, acc.st, expElemType)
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
                               state: TypeCheckerState,
                               expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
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
                          state: TypeCheckerState,
                          expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    val (expectedParamTypes, expectedResultType, s0) = expectedType match {
      case Some(Type.Function(pTypes, rType)) =>
        val st = if (params.length != pTypes.length) {
          state.addError(Pos(SemanticError.LambdaArityMismatch(pTypes.length, params.length), begin, end))
        } else {
          state
        }
        (pTypes, Some(rType), st)
      case _ => (Vector.empty[ProperType[TypeId]], None, state)
    }

    case class ParamAcc(bindings: Vector[UnifiedScopeBinding],
                        attrParams: Vector[Attributed[TypedPhase.LambdaParameter[Attributed]]],
                        paramTypes: Vector[ProperType[TypeId]],
                        st: TypeCheckerState)
    val pInitial = ParamAcc(Vector.empty, Vector.empty, Vector.empty, s0)
    val pRes = params.zipWithIndex.foldLeft(pInitial) { (acc, pair) =>
      val (p, idx) = pair
      val paramName = p.value.name.value match {
        case LinkedInfo.Local(_, _, n, _) => n
        case _ => ""
      }
      val (paramType, attrTyp, nextSt) = p.value.typ match {
        case Some(t) =>
          val (pType, attrT, st1) = checkTypeIdent(t, acc.st)
          val st2 = expectedParamTypes.lift(idx) match {
            case Some(expP) if expP.isGround =>
              if (typeUniverse.hierarchy.isSubtype(expP, pType)) {
                st1
              } else {
                st1.addError(Pos(SemanticError.TypeMismatch(expP, pType), p.begin, p.end))
              }
            case _ => st1
          }
          (pType, Some(attrT), st2)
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
    val (bodyAttr, s1) = checkPosExpression(body, lambdaScope, pRes.st, expectedResultType)
    val s2 = expectedResultType match {
      case Some(expRes) if expRes.isGround =>
        if (typeUniverse.hierarchy.isSubtype(bodyAttr.properType, expRes)) {
          s1
        } else {
          s1.addError(Pos(SemanticError.TypeMismatch(expRes, bodyAttr.properType), body.begin, body.end))
        }
      case _ =>
        s1
    }
    val fnType = Type.Function(pRes.paramTypes, bodyAttr.properType)
    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Lambda(pRes.attrParams, bodyAttr), begin, end, fnType)
    (attr, s2)
  }

  private def checkInterpolatedString(interpolator: LinkedInterpolator,
                                      leading: Option[Pos[String]],
                                      segments: Vector[LinkedPhase.InterpolatorSegment[Pos]],
                                      begin: CharIndex,
                                      end: CharIndex,
                                      scope: UnifiedScope,
                                      state: TypeCheckerState): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    val s1 = interpolator match {
      case LinkedInterpolator.Error(err) => state.addError(Pos(err, begin, end))
      case _ => state
    }
    case class InterpAcc(attrSegments: Vector[TypedPhase.InterpolatorSegment[Attributed]], st: TypeCheckerState)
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

  private def checkMatch(expression: Pos[LinkedPhase.Expression[Pos]],
                         cases: Vector[Pos[LinkedPhase.Case[Pos]]],
                         begin: CharIndex,
                         end: CharIndex,
                         scope: UnifiedScope,
                         state: TypeCheckerState,
                         expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    val (scrutAttr, s1) = checkPosExpression(expression, scope, state)
    val scrutType = scrutAttr.properType
    val patternAnalysisResult = patternChecker.analyzeMatchExhaustiveness(
      scrutType,
      cases,
      expression.begin,
      expression.end
    )
    val s2 = s1.addErrors(patternAnalysisResult.diagnostics)

    case class CaseAcc(attrCases: Vector[Attributed[TypedPhase.Case[Attributed]]],
                       bodyTypes: Vector[ProperType[TypeId]],
                       st: TypeCheckerState)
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
                           state: TypeCheckerState): (Attributed[TypedPhase.Pattern[Attributed]], Vector[UnifiedScopeBinding], TypeCheckerState) = {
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
                               state: TypeCheckerState): (Attributed[TypedPhase.Pattern[Attributed]], Vector[UnifiedScopeBinding], TypeCheckerState) = {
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
            val (attrName, s1) = reportErrorIdent(err, name.begin, name.end, state)
            val attrPat = Attributed[TypedPhase.Pattern[Attributed]](TypedPhase.Pattern.Identifier(attrName), pattern.begin, pattern.end, CoreTypes.NothingT)
            (attrPat, Vector.empty, s1)
          case other =>
            val (attrName, s1) = reportErrorIdent(SemanticError.UnknownIdentifier(other.toString), name.begin, name.end, state)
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
            val (aName, sNext) = reportErrorIdent(err, name.begin, name.end, s1)
            (aName, None, sNext)
          case other =>
            val (aName, sNext) = reportErrorIdent(SemanticError.UnknownIdentifier(other.toString), name.begin, name.end, s1)
            (aName, None, sNext)
        }
        val allBindings = nameBinding.fold(innerBindings)(b => innerBindings :+ b)
        val attrPat = Attributed[TypedPhase.Pattern[Attributed]](TypedPhase.Pattern.As(attrName, attrInner), pattern.begin, pattern.end, fallbackType)
        (attrPat, allBindings, s2)

      case LinkedPhase.Pattern.Typed(inner, ascription) =>
        val (ascribedType, attrAscription, s1) = checkTypeIdent(ascription, state, fallbackType)
        val (attrInner, innerBindings, s2) = checkPatternNode(inner, bindingsMap, ascribedType, s1)
        val attrPat = Attributed[TypedPhase.Pattern[Attributed]](TypedPhase.Pattern.Typed(attrInner, attrAscription), pattern.begin, pattern.end, ascribedType)
        (attrPat, innerBindings, s2)

      case LinkedPhase.Pattern.Tuple(elements) =>
        case class PatTupleAcc(attrElems: Vector[Attributed[TypedPhase.Pattern[Attributed]]],
                               bindings: Vector[UnifiedScopeBinding],
                               types: Vector[ProperType[TypeId]],
                               st: TypeCheckerState)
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
            checkTypeIdent(typeId, state, fallbackType)
        }
        val expectedFieldTypes = patternChecker.productFieldTypes(prodType).getOrElse(Vector.fill(args.size)(CoreTypes.AnyT))
        case class PatProdAcc(attrArgs: Vector[Attributed[TypedPhase.Pattern[Attributed]]],
                              bindings: Vector[UnifiedScopeBinding],
                              st: TypeCheckerState)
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
}

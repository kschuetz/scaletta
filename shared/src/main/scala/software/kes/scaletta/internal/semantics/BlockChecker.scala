package software.kes.scaletta.internal.semantics

import software.kes.scaletta.api._
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.parser.ParseError
import software.kes.scaletta.internal.reporting.{CharIndex, Pos}
import software.kes.scaletta.internal.runtime.CoreTypes
import software.kes.scaletta.internal.semantics.BlockChecker.BlockAcc
import software.kes.scaletta.internal.semantics.SemanticHelpers._
import software.kes.scaletta.internal.types.TypeUniverse

private[semantics] object BlockChecker {
  private final case class BlockAcc(currentScope: UnifiedScope,
                                    attrDecls: Vector[Attributed[TypedPhase.Declaration[Attributed]]],
                                    st: TypeCheckerState)
}

final class BlockChecker private[semantics](typeUniverse: TypeUniverse,
                                            linker: Linker,
                                            patternChecker: PatternChecker,
                                            seqConstructor: Option[Type.Constructor[TypeId]],
                                            checkExpr: (Pos[LinkedPhase.Expression[Pos]], UnifiedScope, TypeCheckerState, Option[ProperType[TypeId]]) => (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState),
                                            checkPattern: (Pos[LinkedPhase.Pattern[Pos]], ProperType[TypeId], TypeCheckerState) => (Attributed[TypedPhase.Pattern[Attributed]], Vector[UnifiedScopeBinding], TypeCheckerState)) {

  def checkInterleavedBlock(declarations: Vector[Pos[DesugaredPhase.Declaration[Pos]]],
                            result: Pos[DesugaredPhase.Expression[Pos]],
                            begin: CharIndex,
                            end: CharIndex,
                            scope: UnifiedScope,
                            state: TypeCheckerState,
                            expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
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

    val initialAcc = BlockAcc(blockScope, Vector.empty, state)

    val blockRes = declarations.foldLeft(initialAcc) { (acc, decl) =>
      decl.value match {
        case DesugaredPhase.Declaration.Val(pattern, rhs) =>
          checkInterleavedValOrLazyVal(pattern, rhs, isLazy = false, decl, acc)

        case DesugaredPhase.Declaration.LazyVal(pattern, rhs) =>
          checkInterleavedValOrLazyVal(pattern, rhs, isLazy = true, decl, acc)

        case DesugaredPhase.Declaration.Def(name, paramGroups, returnType, body) =>
          val defName = name.value.name
          val isDuplicate = acc.currentScope.lookup(defName).exists(_._1 == 0)
          val defSlot = acc.currentScope.frames.headOption.fold(0)(_.slotCount)

          val selfDisallowedScope = disallowSelfRefs(acc.currentScope, Set(defName))
          val (paramBindings, linkedParamGroups) = linker.linkFormalParamGroups(paramGroups, selfDisallowedScope)
          val defBodyScope = selfDisallowedScope.pushFrame(
            ScopeFrame(
              bindings = paramBindings,
              futureInBlock = Set.empty,
              disallowedSelfRefs = Set.empty
            )
          )
          val linkedBody = linker.linkPosExpression(body, defBodyScope)
          val linkedReturnType = returnType.map(rt => linker.ascribeTypeIdent(rt, selfDisallowedScope))
          val linkedName: Pos[LinkedPhase.Ident] = Pos(LinkedInfo.Local(0, defSlot, defName, LocalBindingKind.Def), name.begin, name.end)

          val (attrDecl, defBinding, s1) = checkDefDeclarationCore(
            linkedName,
            linkedParamGroups,
            linkedReturnType,
            linkedBody,
            defSlot,
            defName,
            isDuplicate,
            selfDisallowedScope,
            decl.begin,
            decl.end,
            acc.st
          )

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
          BlockAcc(nextScope, acc.attrDecls :+ attrDecl, s1)

        case DesugaredPhase.Declaration.Error(err) =>
          BlockAcc(acc.currentScope, acc.attrDecls :+ attrErrorDecl(err, decl.begin, decl.end), acc.st)

        case DesugaredPhase.Declaration.UnboundExpression(expr) =>
          val linkedExpr = linker.linkPosExpression(expr, acc.currentScope)
          val (attrExpr, s1) = checkExpr(linkedExpr, acc.currentScope, acc.st, Some(CoreTypes.UnitT))
          val isUnit = typeUniverse.hierarchy.isSubtype(attrExpr.properType, CoreTypes.UnitT)
          val s2 = if (isUnit) s1 else s1.addError(Pos(SemanticError.UnboundExpressionNotUnit(attrExpr.properType), expr.begin, expr.end))
          val attrDecl = Attributed[TypedPhase.Declaration[Attributed]](
            TypedPhase.Declaration.UnboundExpression(attrExpr),
            decl.begin,
            decl.end,
            attrExpr.properType
          )
          BlockAcc(acc.currentScope, acc.attrDecls :+ attrDecl, s2)
      }
    }

    val linkedResult = linker.linkPosExpression(result, blockRes.currentScope)
    val (resultAttr, sFinal) = checkExpr(linkedResult, blockRes.currentScope, blockRes.st, expectedType)
    val attr = Attributed[TypedPhase.Expression[Attributed]](
      TypedPhase.Block(blockRes.attrDecls, resultAttr),
      begin,
      end,
      resultAttr.properType
    )
    (attr, sFinal)
  }

  def checkBlock(declarations: Vector[Pos[LinkedPhase.Declaration[Pos]]],
                 result: Pos[LinkedPhase.Expression[Pos]],
                 begin: CharIndex,
                 end: CharIndex,
                 scope: UnifiedScope,
                 state: TypeCheckerState,
                 expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    val blockInit = BlockAcc(scope.pushFrame(ScopeFrame.empty), Vector.empty, state)
    val blockRes = declarations.foldLeft(blockInit) { (acc, decl) =>
      decl.value match {
        case LinkedPhase.Declaration.Val(pattern, rhs) =>
          checkLinkedValOrLazyVal(pattern, rhs, isLazy = false, decl, acc)

        case LinkedPhase.Declaration.LazyVal(pattern, rhs) =>
          checkLinkedValOrLazyVal(pattern, rhs, isLazy = true, decl, acc)

        case LinkedPhase.Declaration.Def(name, paramGroups, returnType, body) =>
          val (defSlot, defName, s0) = name.value match {
            case LinkedInfo.Local(_, slot, n, _) => (slot, n, acc.st)
            case LinkedInfo.Error(err) =>
              (acc.currentScope.frames.headOption.fold(0)(_.slotCount), "", acc.st.addError(Pos(err, name.begin, name.end)))
            case _ => (acc.currentScope.frames.headOption.fold(0)(_.slotCount), "", acc.st)
          }
          val (attrDecl, defBinding, s1) = checkDefDeclarationCore(
            name,
            paramGroups,
            returnType,
            body,
            defSlot,
            defName,
            isDuplicate = false,
            acc.currentScope,
            decl.begin,
            decl.end,
            s0
          )
          val nextScope = name.value match {
            case LinkedInfo.Error(_) => acc.currentScope
            case _ => acc.currentScope.modifyCurrentFrame(f => f.addBinding(defBinding))
          }
          BlockAcc(nextScope, acc.attrDecls :+ attrDecl, s1)

        case LinkedPhase.Declaration.Error(err) =>
          BlockAcc(acc.currentScope, acc.attrDecls :+ attrErrorDecl(err, decl.begin, decl.end), acc.st)

        case LinkedPhase.Declaration.UnboundExpression(expr) =>
          val (attrExpr, s1) = checkExpr(expr, acc.currentScope, acc.st, Some(CoreTypes.UnitT))
          val isUnit = typeUniverse.hierarchy.isSubtype(attrExpr.properType, CoreTypes.UnitT)
          val s2 = if (isUnit) s1 else s1.addError(Pos(SemanticError.UnboundExpressionNotUnit(attrExpr.properType), expr.begin, expr.end))
          val attrDecl = Attributed[TypedPhase.Declaration[Attributed]](
            TypedPhase.Declaration.UnboundExpression(attrExpr),
            decl.begin,
            decl.end,
            attrExpr.properType
          )
          BlockAcc(acc.currentScope, acc.attrDecls :+ attrDecl, s2)
      }
    }
    val (resultAttr, sFinal) = checkExpr(result, blockRes.currentScope, blockRes.st, expectedType)
    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Block(blockRes.attrDecls, resultAttr), begin, end, resultAttr.properType)
    (attr, sFinal)
  }

  private def checkInterleavedValOrLazyVal(pattern: Pos[DesugaredPhase.Pattern[Pos]],
                                           rhs: Pos[DesugaredPhase.Expression[Pos]],
                                           isLazy: Boolean,
                                           decl: Pos[DesugaredPhase.Declaration[Pos]],
                                           acc: BlockAcc): BlockAcc = {
    val varNames = extractPatternVarNames(pattern)
    val selfDisallowedScope = disallowSelfRefs(acc.currentScope, varNames.toSet)
    val expectedRhsType = extractDesugaredPatternType(pattern, selfDisallowedScope)
    val linkedRhs = linker.linkPosExpression(rhs, selfDisallowedScope)
    val (rhsAttr, s1) = checkExpr(linkedRhs, selfDisallowedScope, acc.st, expectedRhsType)
    val rhsType = rhsAttr.properType

    val kind = if (isLazy) LocalBindingKind.LazyVal else LocalBindingKind.Val
    val (newBindings, bindingMap) = allocatePatternBindings(varNames, acc.currentScope, kind, expectedRhsType.orElse(Some(rhsType)))
    val linkedPattern = linker.linkPattern(pattern, 0, bindingMap, selfDisallowedScope)

    val (attrDecl, typedBindings, s2) = checkValDeclarationCore(isLazy, linkedPattern, rhsAttr, decl.begin, decl.end, s1)

    val nextScope = acc.currentScope.modifyCurrentFrame { f =>
      val updated = f.addBindings(typedBindings)
      updated.copy(futureInBlock = updated.futureInBlock -- varNames)
    }
    BlockAcc(nextScope, acc.attrDecls :+ attrDecl, s2)
  }

  private def checkLinkedValOrLazyVal(pattern: Pos[LinkedPhase.Pattern[Pos]],
                                      rhs: Pos[LinkedPhase.Expression[Pos]],
                                      isLazy: Boolean,
                                      decl: Pos[LinkedPhase.Declaration[Pos]],
                                      acc: BlockAcc): BlockAcc = {
    val expectedRhsType = extractPatternType(pattern)
    val (rhsAttr, s1) = checkExpr(rhs, acc.currentScope, acc.st, expectedRhsType)
    val (attrDecl, newBindings, s2) = checkValDeclarationCore(isLazy, pattern, rhsAttr, decl.begin, decl.end, s1)
    val nextScope = acc.currentScope.modifyCurrentFrame(f => f.addBindings(newBindings))
    BlockAcc(nextScope, acc.attrDecls :+ attrDecl, s2)
  }

  private def disallowSelfRefs(scope: UnifiedScope, names: Set[String]): UnifiedScope =
    scope.modifyCurrentFrame(f =>
      f.copy(
        futureInBlock = f.futureInBlock -- names,
        disallowedSelfRefs = f.disallowedSelfRefs ++ names
      )
    )

  private def attrErrorDecl(err: ParseError,
                            begin: CharIndex,
                            end: CharIndex): Attributed[TypedPhase.Declaration[Attributed]] =
    Attributed[TypedPhase.Declaration[Attributed]](TypedPhase.Declaration.Error(err), begin, end, CoreTypes.UnitT)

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

  private def extractPatternType(pattern: Pos[LinkedPhase.Pattern[Pos]]): Option[ProperType[TypeId]] = pattern.value match {
    case LinkedPhase.Pattern.Typed(_, ascription) => ascription.value.toOption
    case _ => None
  }

  private def extractDesugaredPatternType(pattern: Pos[DesugaredPhase.Pattern[Pos]],
                                          scope: UnifiedScope): Option[ProperType[TypeId]] = pattern.value match {
    case DesugaredPhase.Pattern.Typed(_, ascription) =>
      linker.ascribeTypeIdent(ascription, scope).value.toOption
    case _ => None
  }

  private def checkDefReturnType(returnType: Option[Pos[LinkedPhase.TypeIdent[Pos]]],
                                 bodyType: ProperType[TypeId],
                                 bodyBegin: CharIndex,
                                 bodyEnd: CharIndex,
                                 state: TypeCheckerState): (ProperType[TypeId], Option[Attributed[TypedPhase.TypeIdent[Attributed]]], TypeCheckerState) = returnType match {
    case Some(rt) =>
      val (tpe, attrRt, s1) = checkTypeIdent(rt, state, fallback = bodyType)
      val isSub = typeUniverse.hierarchy.isSubtype(bodyType, tpe)
      val s2 = if (isSub) s1 else s1.addError(Pos(SemanticError.TypeMismatch(tpe, bodyType), bodyBegin, bodyEnd))
      (tpe, Some(attrRt), s2)
    case None =>
      (bodyType, None, state)
  }

  private def checkValDeclarationCore(isLazy: Boolean,
                                      pattern: Pos[LinkedPhase.Pattern[Pos]],
                                      rhsAttr: Attributed[TypedPhase.Expression[Attributed]],
                                      declBegin: CharIndex,
                                      declEnd: CharIndex,
                                      state: TypeCheckerState): (Attributed[TypedPhase.Declaration[Attributed]], Vector[UnifiedScopeBinding], TypeCheckerState) = {
    val rhsType = rhsAttr.properType
    val irrefutableErrOpt = patternChecker.checkValPatternIrrefutable(pattern, rhsType)
    val s1 = irrefutableErrOpt.fold(state)(err => state.addError(Pos(err, pattern.begin, pattern.end)))
    val (attrPattern, newBindings, s2) = checkPattern(pattern, rhsType, s1)
    val bindingErrorOpt = if (extractPatternType(pattern).isDefined) None else errorFromExpression(rhsAttr)
    val bindingsWithError = bindingErrorOpt.fold(newBindings) { err =>
      newBindings.map(_.copy(errorOpt = Some(err)))
    }
    val declNode = if (isLazy) {
      TypedPhase.Declaration.LazyVal(attrPattern, rhsAttr)
    } else {
      TypedPhase.Declaration.Val(attrPattern, rhsAttr)
    }
    val attrDecl = Attributed[TypedPhase.Declaration[Attributed]](declNode, declBegin, declEnd, CoreTypes.UnitT)
    (attrDecl, bindingsWithError, s2)
  }

  private def checkFormalParameter(param: Pos[LinkedPhase.FormalParameter[Pos]],
                                   defaultSlot: Int,
                                   scope: UnifiedScope,
                                   state: TypeCheckerState): (Attributed[TypedPhase.FormalParameter[Attributed]], UnifiedScopeBinding, ProperType[TypeId], TypeCheckerState) = {
    val p = param.value
    val (slot, pName) = p.name.value match {
      case LinkedInfo.Local(_, s, n, _) => (s, n)
      case _ => (defaultSlot, "")
    }
    val (pType, attrTyp, st1) = checkTypeIdent(p.typ, state)
    val (attrDefault, st2) = p.default match {
      case Some(d) =>
        val (dAttr, dSt) = checkExpr(d, scope, st1, Some(pType))
        val isSub = typeUniverse.hierarchy.isSubtype(dAttr.properType, pType)
        val dSt2 = if (isSub) dSt else dSt.addError(Pos(SemanticError.TypeMismatch(pType, dAttr.properType), d.begin, d.end))
        (Some(dAttr), dSt2)
      case None =>
        (None, st1)
    }
    val typedInfo = TypedInfo.Local(0, slot, pName, LocalBindingKind.Parameter, pType)
    val attrName = attrIdent(typedInfo, p.name.begin, p.name.end, pType)
    val attrParam = Attributed[TypedPhase.FormalParameter[Attributed]](
      TypedPhase.FormalParameter(attrName, attrTyp, attrDefault, p.callByName),
      param.begin,
      param.end,
      pType
    )
    val binding = UnifiedScopeBinding(pName, slot, LocalBindingKind.Parameter, Some(pType))
    (attrParam, binding, pType, st2)
  }

  private def checkFormalParamGroups(groups: Vector[Pos[LinkedPhase.FormalParameterGroup[Pos]]],
                                     scope: UnifiedScope,
                                     state: TypeCheckerState): (Vector[Attributed[TypedPhase.FormalParameterGroup[Attributed]]], Vector[UnifiedScopeBinding], Vector[Vector[ProperType[TypeId]]], TypeCheckerState) = {
    case class GroupAcc(attrGroups: Vector[Attributed[TypedPhase.FormalParameterGroup[Attributed]]],
                        bindings: Vector[UnifiedScopeBinding],
                        groupParamTypes: Vector[Vector[ProperType[TypeId]]],
                        st: TypeCheckerState)
    val initial = GroupAcc(Vector.empty, Vector.empty, Vector.empty, state)
    val res = groups.foldLeft(initial) { (acc, group) =>
      case class ParamAcc(attrParams: Vector[Attributed[TypedPhase.FormalParameter[Attributed]]],
                          bindings: Vector[UnifiedScopeBinding],
                          types: Vector[ProperType[TypeId]],
                          st: TypeCheckerState)
      val pInit = ParamAcc(Vector.empty, Vector.empty, Vector.empty, acc.st)
      val pRes = group.value.parameters.foldLeft(pInit) { (pAcc, p) =>
        val defaultSlot = acc.bindings.size + pAcc.bindings.size
        val (attrParam, binding, pType, st2) = checkFormalParameter(p, defaultSlot, scope, pAcc.st)
        ParamAcc(pAcc.attrParams :+ attrParam, pAcc.bindings :+ binding, pAcc.types :+ pType, st2)
      }

      val (attrVariadic, vBinding, vType, st3) = group.value.variadic match {
        case Some(v) =>
          val defaultSlot = acc.bindings.size + pRes.bindings.size
          val (attrParam, binding, pType, stVar) = checkFormalParameter(v, defaultSlot, scope, pRes.st)
          val appliedSeqType: ProperType[TypeId] = seqConstructor match {
            case Some(constructor) => TypeApplier.fromNode(constructor).applyAll(pType)
            case None => pType
          }
          val scopedBinding = binding.copy(tpe = Some(appliedSeqType))
          (Some(attrParam), Some(scopedBinding), Some(pType), stVar)
        case None =>
          (None, None, None, pRes.st)
      }

      val attrGroup = Attributed[TypedPhase.FormalParameterGroup[Attributed]](
        TypedPhase.FormalParameterGroup(pRes.attrParams, attrVariadic),
        group.begin,
        group.end,
        CoreTypes.UnitT
      )
      val allBindings = acc.bindings ++ pRes.bindings ++ vBinding.toVector
      val thisGroupTypes = pRes.types ++ vType.toVector
      GroupAcc(acc.attrGroups :+ attrGroup, allBindings, acc.groupParamTypes :+ thisGroupTypes, st3)
    }

    (res.attrGroups, res.bindings, res.groupParamTypes, res.st)
  }

  private def checkDefDeclarationCore(name: Pos[LinkedPhase.Ident],
                                      paramGroups: Vector[Pos[LinkedPhase.FormalParameterGroup[Pos]]],
                                      returnType: Option[Pos[LinkedPhase.TypeIdent[Pos]]],
                                      body: Pos[LinkedPhase.Expression[Pos]],
                                      defSlot: Int,
                                      defName: String,
                                      isDuplicate: Boolean,
                                      outerScope: UnifiedScope,
                                      declBegin: CharIndex,
                                      declEnd: CharIndex,
                                      state: TypeCheckerState): (Attributed[TypedPhase.Declaration[Attributed]], UnifiedScopeBinding, TypeCheckerState) = {
    val (attrParamGroups, paramBindings, paramGroupTypes, s1) = checkFormalParamGroups(paramGroups, outerScope, state)
    val defBodyScope = outerScope.pushFrame(
      ScopeFrame(
        bindings = paramBindings,
        futureInBlock = Set.empty,
        disallowedSelfRefs = Set.empty
      )
    )
    val expectedBodyType = returnType.flatMap(_.value.toOption)
    val (bodyAttr, s2) = checkExpr(body, defBodyScope, s1, expectedBodyType)
    val bodyType = bodyAttr.properType
    val (finalRetType, attrRetType, s3) = checkDefReturnType(returnType, bodyType, body.begin, body.end, s2)
    val fnType: ProperType[TypeId] = paramGroupTypes.foldRight(finalRetType) { (groupTypes, accType) =>
      Type.Function(groupTypes, accType)
    }

    val (typedInfo, s4) = if (isDuplicate) {
      (TypedInfo.Error(SemanticError.DuplicateDefinition(defName)), s3.addError(Pos(SemanticError.DuplicateDefinition(defName), name.begin, name.end)))
    } else {
      name.value match {
        case LinkedInfo.Error(err) => (TypedInfo.Error(err), s3)
        case _ => (TypedInfo.Local(0, defSlot, defName, LocalBindingKind.Def, fnType), s3)
      }
    }
    val attrName = attrIdent(typedInfo, name.begin, name.end, fnType)
    val callParamGroups = attrParamGroups.map { attrGroup =>
      val formals = attrGroup.value.parameters.map { p =>
        val formalName = p.value.name.value match {
          case TypedInfo.Local(_, _, n, _, _) => n
          case _ => ""
        }
        CallFormal(
          formalName,
          p.properType,
          p.value.callByName,
          p.value.default
        )
      }
      val variadicFormal = attrGroup.value.variadic.map { v =>
        val formalName = v.value.name.value match {
          case TypedInfo.Local(_, _, n, _, _) => n
          case _ => ""
        }
        CallFormal(
          formalName,
          v.properType,
          v.value.callByName,
          v.value.default
        )
      }
      CallParamGroup(formals, variadicFormal)
    }
    val callSig = CallSignature(callParamGroups)
    val defBinding = UnifiedScopeBinding(defName, defSlot, LocalBindingKind.Def, Some(fnType), Some(callSig))
    val attrDecl = Attributed[TypedPhase.Declaration[Attributed]](
      TypedPhase.Declaration.Def(attrName, attrParamGroups, attrRetType, bodyAttr),
      declBegin,
      declEnd,
      CoreTypes.UnitT
    )
    (attrDecl, defBinding, s4)
  }
}

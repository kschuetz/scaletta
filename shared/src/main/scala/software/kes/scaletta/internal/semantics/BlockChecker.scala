package software.kes.scaletta.internal.semantics

import software.kes.scaletta.api._
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.reporting.{CharIndex, Pos}
import software.kes.scaletta.internal.runtime.CoreTypes
import software.kes.scaletta.internal.semantics.SemanticHelpers._
import software.kes.scaletta.internal.types.TypeUniverse

final class BlockChecker private[semantics](typeUniverse: TypeUniverse,
                                            linker: Linker,
                                            patternChecker: PatternChecker,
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

    case class BlockAcc(currentScope: UnifiedScope,
                        attrDecls: Vector[Attributed[TypedPhase.Declaration[Attributed]]],
                        st: TypeCheckerState)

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
          val linkedRhs = linker.linkPosExpression(rhs, selfDisallowedScope)
          val (rhsAttr, s1) = checkExpr(linkedRhs, selfDisallowedScope, acc.st, expectedRhsType)
          val rhsType = rhsAttr.properType

          val (newBindings, bindingMap) = allocatePatternBindings(varNames, acc.currentScope, LocalBindingKind.Val, Some(rhsType))
          val linkedPattern = linker.linkPattern(pattern, 0, bindingMap, selfDisallowedScope)

          val (attrDecl, typedBindings, s2) = checkValDeclarationCore(isLazy = false, linkedPattern, rhsAttr, decl.begin, decl.end, s1)

          val nextScope = acc.currentScope.modifyCurrentFrame { f =>
            val updated = f.addBindings(typedBindings)
            updated.copy(futureInBlock = updated.futureInBlock -- varNames)
          }
          BlockAcc(nextScope, acc.attrDecls :+ attrDecl, s2)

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
          val (rhsAttr, s1) = checkExpr(linkedRhs, selfDisallowedScope, acc.st, expectedRhsType)
          val rhsType = rhsAttr.properType

          val (newBindings, bindingMap) = allocatePatternBindings(varNames, acc.currentScope, LocalBindingKind.LazyVal, Some(rhsType))
          val linkedPattern = linker.linkPattern(pattern, 0, bindingMap, selfDisallowedScope)

          val (attrDecl, typedBindings, s2) = checkValDeclarationCore(isLazy = true, linkedPattern, rhsAttr, decl.begin, decl.end, s1)

          val nextScope = acc.currentScope.modifyCurrentFrame { f =>
            val updated = f.addBindings(typedBindings)
            updated.copy(futureInBlock = updated.futureInBlock -- varNames)
          }
          BlockAcc(nextScope, acc.attrDecls :+ attrDecl, s2)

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
    case class BlockAcc(currentScope: UnifiedScope,
                        attrDecls: Vector[Attributed[TypedPhase.Declaration[Attributed]]],
                        st: TypeCheckerState)
    val blockInit = BlockAcc(scope.pushFrame(ScopeFrame.empty), Vector.empty, state)
    val blockRes = declarations.foldLeft(blockInit) { (acc, decl) =>
      decl.value match {
        case LinkedPhase.Declaration.Val(pattern, rhs) =>
          val expectedRhsType = extractPatternType(pattern)
          val (rhsAttr, s1) = checkExpr(rhs, acc.currentScope, acc.st, expectedRhsType)
          val (attrDecl, newBindings, s2) = checkValDeclarationCore(isLazy = false, pattern, rhsAttr, decl.begin, decl.end, s1)
          val nextScope = acc.currentScope.modifyCurrentFrame(f => f.addBindings(newBindings))
          BlockAcc(nextScope, acc.attrDecls :+ attrDecl, s2)

        case LinkedPhase.Declaration.LazyVal(pattern, rhs) =>
          val expectedRhsType = extractPatternType(pattern)
          val (rhsAttr, s1) = checkExpr(rhs, acc.currentScope, acc.st, expectedRhsType)
          val (attrDecl, newBindings, s2) = checkValDeclarationCore(isLazy = true, pattern, rhsAttr, decl.begin, decl.end, s1)
          val nextScope = acc.currentScope.modifyCurrentFrame(f => f.addBindings(newBindings))
          BlockAcc(nextScope, acc.attrDecls :+ attrDecl, s2)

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
          val attrDecl: Attributed[TypedPhase.Declaration[Attributed]] = Attributed[TypedPhase.Declaration[Attributed]](TypedPhase.Declaration.Error(err), decl.begin, decl.end, CoreTypes.UnitT)
          BlockAcc(acc.currentScope, acc.attrDecls :+ attrDecl, acc.st)
      }
    }
    val (resultAttr, sFinal) = checkExpr(result, blockRes.currentScope, blockRes.st, expectedType)
    val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Block(blockRes.attrDecls, resultAttr), begin, end, resultAttr.properType)
    (attr, sFinal)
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
    val declNode = if (isLazy) {
      TypedPhase.Declaration.LazyVal(attrPattern, rhsAttr)
    } else {
      TypedPhase.Declaration.Val(attrPattern, rhsAttr)
    }
    val attrDecl = Attributed[TypedPhase.Declaration[Attributed]](declNode, declBegin, declEnd, CoreTypes.UnitT)
    (attrDecl, newBindings, s2)
  }

  private def checkFormalParamGroups(groups: Vector[Pos[LinkedPhase.FormalParameterGroup[Pos]]],
                                     scope: UnifiedScope,
                                     state: TypeCheckerState): (Vector[Attributed[TypedPhase.FormalParameterGroup[Attributed]]], Vector[UnifiedScopeBinding], Vector[ProperType[TypeId]], TypeCheckerState) = {
    case class GroupAcc(attrGroups: Vector[Attributed[TypedPhase.FormalParameterGroup[Attributed]]],
                        bindings: Vector[UnifiedScopeBinding],
                        types: Vector[ProperType[TypeId]],
                        st: TypeCheckerState)
    val initial = GroupAcc(Vector.empty, Vector.empty, Vector.empty, state)
    val res = groups.foldLeft(initial) { (acc, group) =>
      case class ParamAcc(attrParams: Vector[Attributed[TypedPhase.FormalParameter[Attributed]]],
                          bindings: Vector[UnifiedScopeBinding],
                          types: Vector[ProperType[TypeId]],
                          st: TypeCheckerState)
      val pInit = ParamAcc(Vector.empty, Vector.empty, Vector.empty, acc.st)
      val pRes = group.value.parameters.foldLeft(pInit) { (pAcc, p) =>
        val (slot, pName) = p.value.name.value match {
          case LinkedInfo.Local(_, s, n, _) => (s, n)
          case _ => (acc.bindings.size + pAcc.bindings.size, "")
        }
        val (pType, attrTyp, st1) = checkTypeIdent(p.value.typ, pAcc.st)
        val (attrDefault, st2) = p.value.default match {
          case Some(d) =>
            val (dAttr, dSt) = checkExpr(d, scope, st1, None)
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
          val (vType, attrTyp, stVar) = checkTypeIdent(v.value.typ, pRes.st)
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
    val (attrParamGroups, paramBindings, paramTypes, s1) = checkFormalParamGroups(paramGroups, outerScope, state)
    val defBodyScope = outerScope.pushFrame(
      ScopeFrame(
        bindings = paramBindings,
        futureInBlock = Set.empty,
        disallowedSelfRefs = Set.empty
      )
    )
    val (bodyAttr, s2) = checkExpr(body, defBodyScope, s1, None)
    val bodyType = bodyAttr.properType
    val (finalRetType, attrRetType, s3) = checkDefReturnType(returnType, bodyType, body.begin, body.end, s2)
    val fnType = Type.Function(paramTypes, finalRetType)

    val (typedInfo, s4) = if (isDuplicate) {
      (TypedInfo.Error(SemanticError.DuplicateDefinition(defName)), s3.addError(Pos(SemanticError.DuplicateDefinition(defName), name.begin, name.end)))
    } else {
      name.value match {
        case LinkedInfo.Error(err) => (TypedInfo.Error(err), s3)
        case _ => (TypedInfo.Local(0, defSlot, defName, LocalBindingKind.Def, fnType), s3)
      }
    }
    val attrName = attrIdent(typedInfo, name.begin, name.end, fnType)
    val defBinding = UnifiedScopeBinding(defName, defSlot, LocalBindingKind.Def, Some(fnType))
    val attrDecl = Attributed[TypedPhase.Declaration[Attributed]](
      TypedPhase.Declaration.Def(attrName, attrParamGroups, attrRetType, bodyAttr),
      declBegin,
      declEnd,
      CoreTypes.UnitT
    )
    (attrDecl, defBinding, s4)
  }
}

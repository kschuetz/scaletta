package software.kes.scaletta.internal.semantics

import software.kes.scaletta.api._
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.builtins.{MethodResolver, NativeFunctionDefinition, OverloadResolver}
import software.kes.scaletta.internal.library.standard.StandardTypes
import software.kes.scaletta.internal.reporting.{CharIndex, Pos}
import software.kes.scaletta.internal.runtime.CoreTypes
import software.kes.scaletta.internal.semantics.SemanticHelpers._
import software.kes.scaletta.internal.symbols.SignatureQuery
import software.kes.scaletta.internal.types.{TypeUnification, TypeUniverse}

private[semantics] object CallChecker {
  sealed trait CandidateExpectedTypeResult

  object CandidateExpectedTypeResult {
    final case class Expected(expectedType: ProperType[TypeId]) extends CandidateExpectedTypeResult

    case object None extends CandidateExpectedTypeResult

    case object DivergentConflict extends CandidateExpectedTypeResult
  }

  sealed trait TypeArgsResult

  object TypeArgsResult {
    final case class Success(candidates: Vector[NativeFunctionDefinition],
                             subs: Map[Type.Variable, ProperType[TypeId]],
                             state: TypeCheckerState) extends TypeArgsResult

    final case class ArityMismatch(error: SemanticError.TypeArgumentArityMismatch,
                                   state: TypeCheckerState) extends TypeArgsResult
  }
}

final class CallChecker private[semantics](typeUniverse: TypeUniverse,
                                           methodResolver: MethodResolver,
                                           checkExpr: (Pos[LinkedPhase.Expression[Pos]], UnifiedScope, TypeCheckerState, Option[ProperType[TypeId]]) => (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState)) {

  import CallChecker._

  def checkCallInfix(left: Pos[LinkedPhase.Expression[Pos]],
                     operation: Pos[LinkedPhase.Ident],
                     typeArgs: Vector[Pos[LinkedPhase.TypeArgument[Pos]]],
                     right: Pos[LinkedPhase.Expression[Pos]],
                     begin: CharIndex,
                     end: CharIndex,
                     scope: UnifiedScope,
                     state: TypeCheckerState,
                     expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    val (leftAttr, s1) = checkExpr(left, scope, state, None)
    val (attrTypeArgs, sTypeArgs) = checkTypeArgs(typeArgs, s1)

    operation.value match {
      case LinkedInfo.MethodCandidates(nameStr, _, candidates) =>
        checkInfixCandidates(candidates, nameStr, isMethod = true, leftAttr, operation, typeArgs, attrTypeArgs, right, begin, end, scope, sTypeArgs, expectedType)

      case LinkedInfo.StaticFunctionCandidates(nameStr, _, candidates) =>
        checkInfixCandidates(candidates, nameStr, isMethod = false, leftAttr, operation, typeArgs, attrTypeArgs, right, begin, end, scope, sTypeArgs, expectedType)

      case LinkedInfo.Error(err) =>
        buildErrorCallInfix(leftAttr, operation, attrTypeArgs, right, begin, end, err, scope, s1)

      case other =>
        val err = SemanticError.UnknownIdentifier(other.toString)
        buildErrorCallInfix(leftAttr, operation, attrTypeArgs, right, begin, end, err, scope, s1)
    }
  }

  def checkCallStandard(target: Pos[LinkedPhase.Expression[Pos]],
                        typeArgs: Vector[Pos[LinkedPhase.TypeArgument[Pos]]],
                        args: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                        begin: CharIndex,
                        end: CharIndex,
                        scope: UnifiedScope,
                        state: TypeCheckerState,
                        expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    val (attrTypeArgs, s1) = checkTypeArgs(typeArgs, state)

    target.value match {
      case LinkedPhase.Reference(id) =>
        id.value match {
          case LinkedInfo.StaticFunctionCandidates(name, _, candidates) =>
            checkStandardCandidates(
              candidates,
              name,
              isMethod = false,
              receiverType = None,
              (typedInfo, tpe) => {
                val attrId = attrIdent(typedInfo, id.begin, id.end, tpe)
                Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, tpe)
              },
              typeArgs,
              attrTypeArgs,
              args,
              begin,
              end,
              scope,
              s1,
              expectedType
            )

          case LinkedInfo.MethodCandidates(name, _, candidates) =>
            checkStandardCandidates(
              candidates,
              name,
              isMethod = true,
              receiverType = None,
              (typedInfo, tpe) => {
                val attrId = attrIdent(typedInfo, id.begin, id.end, tpe)
                Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, tpe)
              },
              typeArgs,
              attrTypeArgs,
              args,
              begin,
              end,
              scope,
              s1,
              expectedType
            )

          case LinkedInfo.Local(depth, slot, name, kind) =>
            scope.lookup(name) match {
              case Some((foundDepth, binding)) =>
                val tpe = binding.tpe.fold[ProperType[TypeId]](CoreTypes.AnyT)(identity)
                val typedInfo = TypedInfo.Local(foundDepth, binding.slot, name, binding.kind, tpe)
                val attrId = attrIdent(typedInfo, id.begin, id.end, tpe)
                val attrTarget = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, tpe)
                checkFunctionValueCall(attrTarget, tpe, args, attrTypeArgs, begin, end, scope, s1, name)
              case None =>
                val err = SemanticError.UnknownIdentifier(name)
                buildErrorCallStandard(
                  (info, tpe) => Attributed(TypedPhase.Reference(attrIdent(info, id.begin, id.end, tpe)), target.begin, target.end, tpe),
                  attrTypeArgs,
                  args,
                  begin,
                  end,
                  err,
                  id.begin,
                  id.end,
                  scope,
                  s1
                )
            }

          case LinkedInfo.Error(err) =>
            buildErrorCallStandard(
              (info, tpe) => Attributed(TypedPhase.Reference(attrIdent(info, id.begin, id.end, tpe)), target.begin, target.end, tpe),
              attrTypeArgs,
              args,
              begin,
              end,
              err,
              id.begin,
              id.end,
              scope,
              s1
            )

          case other =>
            val err = SemanticError.UnknownIdentifier(other.toString)
            buildErrorCallStandard(
              (info, tpe) => Attributed(TypedPhase.Reference(attrIdent(info, id.begin, id.end, tpe)), target.begin, target.end, tpe),
              attrTypeArgs,
              args,
              begin,
              end,
              err,
              id.begin,
              id.end,
              scope,
              s1
            )
        }

      case LinkedPhase.Select(qualifier, nameIdent) =>
        val (qualAttr, sQual) = nameIdent.value match {
          case LinkedInfo.StaticFunctionCandidates(_, _, _) =>
            (attrNamespaceQualifier(qualifier), s1)
          case _ =>
            checkExpr(qualifier, scope, s1, None)
        }
        val qualType = qualAttr.properType
        nameIdent.value match {
          case LinkedInfo.MethodCandidates(nameStr, _, candidates) =>
            checkStandardCandidates(
              candidates,
              nameStr,
              isMethod = true,
              receiverType = Some(qualType),
              (typedInfo, tpe) => {
                val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, tpe)
                Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, tpe)
              },
              typeArgs,
              attrTypeArgs,
              args,
              begin,
              end,
              scope,
              sQual,
              expectedType
            )

          case LinkedInfo.FieldSite(nameStr) =>
            val candidates = methodResolver.getMethodCandidates(qualType, Name(nameStr), SignatureQuery.empty)
            if (candidates.nonEmpty) {
              checkStandardCandidates(
                candidates.toVector,
                nameStr,
                isMethod = true,
                receiverType = Some(qualType),
                (typedInfo, tpe) => {
                  val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, tpe)
                  Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, tpe)
                },
                typeArgs,
                attrTypeArgs,
                args,
                begin,
                end,
                scope,
                sQual,
                expectedType
              )
            } else {
              buildErrorCallStandardWithArgTypes(
                (info, tpe) => Attributed(TypedPhase.Select(qualAttr, attrIdent(info, nameIdent.begin, nameIdent.end, tpe)), target.begin, target.end, tpe),
                attrTypeArgs,
                args,
                begin,
                end,
                argTypes => SemanticError.NoSuchMethod(qualType, nameStr, argTypes.flatten),
                begin,
                end,
                scope,
                sQual
              )
            }

          case LinkedInfo.StaticFunctionCandidates(nameStr, _, candidates) =>
            checkStandardCandidates(
              candidates,
              nameStr,
              isMethod = false,
              receiverType = None,
              (typedInfo, tpe) => {
                val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, tpe)
                Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, tpe)
              },
              typeArgs,
              attrTypeArgs,
              args,
              begin,
              end,
              scope,
              sQual,
              expectedType
            )

          case LinkedInfo.Error(err) =>
            buildErrorCallStandard(
              (info, tpe) => Attributed(TypedPhase.Select(qualAttr, attrIdent(info, nameIdent.begin, nameIdent.end, tpe)), target.begin, target.end, tpe),
              attrTypeArgs,
              args,
              begin,
              end,
              err,
              nameIdent.begin,
              nameIdent.end,
              scope,
              sQual
            )

          case other =>
            val err = SemanticError.UnknownIdentifier(other.toString)
            buildErrorCallStandard(
              (info, tpe) => Attributed(TypedPhase.Select(qualAttr, attrIdent(info, nameIdent.begin, nameIdent.end, tpe)), target.begin, target.end, tpe),
              attrTypeArgs,
              args,
              begin,
              end,
              err,
              nameIdent.begin,
              nameIdent.end,
              scope,
              sQual
            )
        }

      case other =>
        val (attrTarget, sTarget) = checkExpr(target, scope, s1, None)
        val targetType = attrTarget.properType
        checkFunctionValueCall(attrTarget, targetType, args, attrTypeArgs, begin, end, scope, sTarget, "<function>")
    }
  }

  private def buildErrorCallInfix(leftAttr: Attributed[TypedPhase.Expression[Attributed]],
                                  operation: Pos[LinkedPhase.Ident],
                                  attrTypeArgs: Vector[Attributed[TypedPhase.TypeArgument[Attributed]]],
                                  right: Pos[LinkedPhase.Expression[Pos]],
                                  begin: CharIndex,
                                  end: CharIndex,
                                  err: SemanticError,
                                  scope: UnifiedScope,
                                  state: TypeCheckerState): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    val (rightAttr, sRight) = checkExpr(right, scope, state, None)
    val sFinal = sRight.addError(Pos(err, operation.begin, operation.end))
    val typedInfo = TypedInfo.Error(err)
    val attrOp = attrIdent(typedInfo, operation.begin, operation.end, CoreTypes.NothingT)
    val attr = Attributed[TypedPhase.Expression[Attributed]](
      TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr),
      begin,
      end,
      CoreTypes.NothingT
    )
    (attr, sFinal)
  }

  private def buildErrorCallStandard(targetBuilder: (TypedInfo, ProperType[TypeId]) => Attributed[TypedPhase.Expression[Attributed]],
                                     attrTypeArgs: Vector[Attributed[TypedPhase.TypeArgument[Attributed]]],
                                     args: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                     begin: CharIndex,
                                     end: CharIndex,
                                     err: SemanticError,
                                     errBegin: CharIndex,
                                     errEnd: CharIndex,
                                     scope: UnifiedScope,
                                     state: TypeCheckerState): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    buildErrorCallStandardWithArgTypes(
      targetBuilder,
      attrTypeArgs,
      args,
      begin,
      end,
      _ => err,
      errBegin,
      errEnd,
      scope,
      state
    )
  }

  private def buildErrorCallStandardWithArgTypes(targetBuilder: (TypedInfo, ProperType[TypeId]) => Attributed[TypedPhase.Expression[Attributed]],
                                                 attrTypeArgs: Vector[Attributed[TypedPhase.TypeArgument[Attributed]]],
                                                 args: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                                 begin: CharIndex,
                                                 end: CharIndex,
                                                 errBuilder: Vector[Vector[ProperType[TypeId]]] => SemanticError,
                                                 errBegin: CharIndex,
                                                 errEnd: CharIndex,
                                                 scope: UnifiedScope,
                                                 state: TypeCheckerState): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    val (attrArgs, argTypes, sArgs) = checkArgumentGroups(args, scope, state)
    val err = errBuilder(argTypes)
    val sFinal = sArgs.addError(Pos(err, errBegin, errEnd))
    val typedInfo = TypedInfo.Error(err)
    val attrTarget = targetBuilder(typedInfo, CoreTypes.NothingT)
    val attr = Attributed[TypedPhase.Expression[Attributed]](
      TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs),
      begin,
      end,
      CoreTypes.NothingT
    )
    (attr, sFinal)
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

  private def attrArgument(attrVal: Attributed[TypedPhase.Expression[Attributed]],
                           nameOpt: Option[Pos[LinkedPhase.Ident]],
                           begin: CharIndex,
                           end: CharIndex): Attributed[TypedPhase.Argument[Attributed]] = {
    val attrName = nameOpt.map { n =>
      attrIdent(TypedInfo.FieldAccess(n.value.toString, attrVal.properType), n.begin, n.end, attrVal.properType)
    }
    Attributed[TypedPhase.Argument[Attributed]](TypedPhase.Argument(attrVal, attrName), begin, end, attrVal.properType)
  }

  private def checkSplatArgument(splat: Pos[LinkedPhase.Argument[Pos]],
                                 scope: UnifiedScope,
                                 state: TypeCheckerState): (Attributed[TypedPhase.Argument[Attributed]], Option[ProperType[TypeId]], TypeCheckerState) = {
    val (attrVal, nextSt) = checkExpr(splat.value.value, scope, state, None)
    val attrSplatArg = attrArgument(attrVal, splat.value.name, splat.begin, splat.end)
    extractCollectionElementType(attrVal.properType) match {
      case Some(elemType) =>
        (attrSplatArg, Some(elemType), nextSt)
      case None =>
        val errSt = nextSt.addError(Pos(SemanticError.SplatNonCollection(attrVal.properType), splat.begin, splat.end))
        (attrSplatArg, Some(CoreTypes.NothingT), errSt)
    }
  }

  private def checkArgumentWithExpected(arg: Pos[LinkedPhase.Expression[Pos]],
                                        expectedType: Option[ProperType[TypeId]],
                                        scope: UnifiedScope,
                                        state: TypeCheckerState): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    arg.value match {
      case LinkedPhase.Lambda(_, _) =>
        checkExpr(arg, scope, state, expectedType)
      case _ =>
        checkExpr(arg, scope, state, None)
    }
  }

  private def checkArgumentGroups(groups: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                  scope: UnifiedScope,
                                  state: TypeCheckerState): (Vector[Attributed[TypedPhase.ArgumentGroup[Attributed]]], Vector[Vector[ProperType[TypeId]]], TypeCheckerState) =
    checkArgumentGroupsWithExpected(groups, Vector.empty, scope, state)

  private def checkArgumentGroupsWithExpected(groups: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                              expectedParamTypes: Vector[ProperType[TypeId]],
                                              scope: UnifiedScope,
                                              state: TypeCheckerState): (Vector[Attributed[TypedPhase.ArgumentGroup[Attributed]]], Vector[Vector[ProperType[TypeId]]], TypeCheckerState) = {
    final case class GroupsAcc(attrGroups: Vector[Attributed[TypedPhase.ArgumentGroup[Attributed]]],
                               groupTypes: Vector[Vector[ProperType[TypeId]]],
                               st: TypeCheckerState)
    val initial = GroupsAcc(Vector.empty, Vector.empty, state)
    val res = groups.zipWithIndex.foldLeft(initial) { case (acc, (group, groupIdx)) =>
      final case class ArgGroupAcc(attrArgs: Vector[Attributed[TypedPhase.Argument[Attributed]]],
                                   argTypes: Vector[ProperType[TypeId]],
                                   st: TypeCheckerState)
      val groupInit = ArgGroupAcc(Vector.empty, Vector.empty, acc.st)
      val groupRes = group.value.arguments.zipWithIndex.foldLeft(groupInit) { case (gAcc, (arg, argIdx)) =>
        val expType = if (groupIdx == 0) expectedParamTypes.lift(argIdx) else None
        val (attrVal, nextSt) = checkArgumentWithExpected(arg.value.value, expType, scope, gAcc.st)
        val attrArg = attrArgument(attrVal, arg.value.name, arg.begin, arg.end)
        ArgGroupAcc(gAcc.attrArgs :+ attrArg, gAcc.argTypes :+ attrVal.properType, nextSt)
      }
      val (attrSplat, splatElemType, finalSt) = group.value.splat match {
        case Some(splat) =>
          val (attrSplatArg, elemType, nextSt) = checkSplatArgument(splat, scope, groupRes.st)
          (Some(attrSplatArg), elemType, nextSt)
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

  private def conflictOrNone(argExpr: Pos[LinkedPhase.Expression[Pos]]): CandidateExpectedTypeResult =
    if (isUnascribedLambda(argExpr)) CandidateExpectedTypeResult.DivergentConflict
    else CandidateExpectedTypeResult.None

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
              conflictOrNone(argExpr)
            }
          } else {
            conflictOrNone(argExpr)
          }

        case None =>
          val allIdentical = candidateFormalTypes.forall(_ == candidateFormalTypes.head)
          if (allIdentical) {
            CandidateExpectedTypeResult.Expected(candidateFormalTypes.head)
          } else {
            conflictOrNone(argExpr)
          }
      }
    }
  }

  private def inferPass1GroupSubs(group: Pos[LinkedPhase.ArgumentGroup[Pos]],
                                  candidateFormalGroups: Vector[(Vector[FormalParameter], Option[VariadicParameter])],
                                  currentSubs: Map[Type.Variable, ProperType[TypeId]],
                                  scope: UnifiedScope,
                                  state: TypeCheckerState): Map[Type.Variable, ProperType[TypeId]] = {
    if (candidateFormalGroups.isEmpty) currentSubs
    else {
      val fixedSubs = group.value.arguments.zipWithIndex.foldLeft(currentSubs) { case (subsAcc, (arg, argIdx)) =>
        val formalTypesAtIdx = candidateFormalGroups.foldLeft(Vector.empty[Type[TypeId]]) { (tAcc, fg) =>
          fg._1.lift(argIdx).fold(tAcc)(param => tAcc :+ param.typ)
        }
        if (formalTypesAtIdx.nonEmpty && formalTypesAtIdx.forall(_ == formalTypesAtIdx.head)) {
          arg.value.value.value match {
            case LinkedPhase.Lambda(_, _) =>
              subsAcc
            case _ =>
              val (attrVal, _) = checkExpr(arg.value.value, scope, state, None)
              val specializedFormal = TypeUnification.instantiate(formalTypesAtIdx.head, subsAcc)
              TypeUnification.unify(specializedFormal, attrVal.properType, subsAcc, Some(typeUniverse.hierarchy)).getOrElse(subsAcc)
          }
        } else {
          subsAcc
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
                val (attrVal, _) = checkExpr(arg.value.value, scope, state, None)
                accTypes :+ attrVal.properType
            }
          } else {
            accTypes
          }
        }
        val splatElemType = group.value.splat.flatMap { splat =>
          val (attrVal, _) = checkExpr(splat.value.value, scope, state, None)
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
    }
  }

  private def checkCandidateArgument(arg: Pos[LinkedPhase.Argument[Pos]],
                                     argIdx: Int,
                                     groupIdx: Int,
                                     applicableCandidates: Vector[NativeFunctionDefinition],
                                     isMethod: Boolean,
                                     callName: Option[String],
                                     callPos: Option[(CharIndex, CharIndex)],
                                     currentSubs: Map[Type.Variable, ProperType[TypeId]],
                                     scope: UnifiedScope,
                                     state: TypeCheckerState): (Attributed[TypedPhase.Argument[Attributed]], ProperType[TypeId], Map[Type.Variable, ProperType[TypeId]], TypeCheckerState, Boolean) = {
    val candidateFormalTypes = candidateFormalParamTypes(applicableCandidates, groupIdx, argIdx, isMethod, currentSubs)
    val expectedResult = computeCandidateExpectedType(candidateFormalTypes, arg.value.value)
    val (expectedType, isConflict) = expectedResult match {
      case CandidateExpectedTypeResult.Expected(t) => (Some(t), false)
      case CandidateExpectedTypeResult.None => (None, false)
      case CandidateExpectedTypeResult.DivergentConflict => (None, true)
    }

    val (attrVal, nextSt) = if (isConflict) {
      val (rawAttr, _) = checkExpr(arg.value.value, scope, TypeCheckerState.empty, None)
      val err = SemanticError.AmbiguousCall(callName.getOrElse(""), applicableCandidates.size)
      val (errBegin, errEnd) = callPos.getOrElse((arg.begin, arg.end))
      (rawAttr, state.addError(Pos(err, errBegin, errEnd)))
    } else {
      checkArgumentWithExpected(arg.value.value, expectedType, scope, state)
    }

    val nextSubs = unifyLeadingFormal(candidateFormalTypes, attrVal.properType, currentSubs)
    val attrArg = attrArgument(attrVal, arg.value.name, arg.begin, arg.end)
    (attrArg, attrVal.properType, nextSubs, nextSt, isConflict)
  }

  private def checkCandidateSplat(splatOpt: Option[Pos[LinkedPhase.Argument[Pos]]],
                                  splatIdx: Int,
                                  groupIdx: Int,
                                  applicableCandidates: Vector[NativeFunctionDefinition],
                                  isMethod: Boolean,
                                  currentSubs: Map[Type.Variable, ProperType[TypeId]],
                                  scope: UnifiedScope,
                                  state: TypeCheckerState): (Option[Attributed[TypedPhase.Argument[Attributed]]], Option[ProperType[TypeId]], Map[Type.Variable, ProperType[TypeId]], TypeCheckerState) = {
    splatOpt match {
      case Some(splat) =>
        val (attrSplatArg, elemTypeOpt, nextSt) = checkSplatArgument(splat, scope, state)
        val nextSubs = elemTypeOpt match {
          case Some(elemType) =>
            val candidateFormalTypes = candidateFormalParamTypes(applicableCandidates, groupIdx, splatIdx, isMethod, currentSubs)
            unifyLeadingFormal(candidateFormalTypes, elemType, currentSubs)
          case None =>
            currentSubs
        }
        (Some(attrSplatArg), elemTypeOpt, nextSubs, nextSt)
      case None =>
        (None, None, currentSubs, state)
    }
  }

  private def checkArgumentGroupsWithCandidates(groups: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                                candidates: Vector[NativeFunctionDefinition],
                                                isMethod: Boolean,
                                                receiverType: Option[ProperType[TypeId]],
                                                scope: UnifiedScope,
                                                state: TypeCheckerState,
                                                explicitSubs: Map[Type.Variable, ProperType[TypeId]] = Map.empty,
                                                callName: Option[String] = None,
                                                callPos: Option[(CharIndex, CharIndex)] = None): (Vector[Attributed[TypedPhase.ArgumentGroup[Attributed]]], Vector[Vector[ProperType[TypeId]]], TypeCheckerState, Boolean) = {
    val (applicableCandidates, initialSubs) = filterCandidatesAndInferReceiverSubs(candidates, receiverType, isMethod, explicitSubs)

    final case class GroupsAcc(attrGroups: Vector[Attributed[TypedPhase.ArgumentGroup[Attributed]]],
                               groupTypes: Vector[Vector[ProperType[TypeId]]],
                               subs: Map[Type.Variable, ProperType[TypeId]],
                               st: TypeCheckerState,
                               hadConflict: Boolean)

    final case class ArgGroupAcc(attrArgs: Vector[Attributed[TypedPhase.Argument[Attributed]]],
                                 argTypes: Vector[ProperType[TypeId]],
                                 subs: Map[Type.Variable, ProperType[TypeId]],
                                 st: TypeCheckerState,
                                 hadConflict: Boolean)

    val initial = GroupsAcc(Vector.empty, Vector.empty, initialSubs, state, hadConflict = false)

    val res = groups.zipWithIndex.foldLeft(initial) { case (acc, (group, groupIdx)) =>
      val candidateFormalGroups = applicableCandidates.foldLeft(Vector.empty[(Vector[FormalParameter], Option[VariadicParameter])]) { (cAcc, c) =>
        formalParamGroup(c, groupIdx, isMethod).fold(cAcc)(cAcc :+ _)
      }

      val pass1Subs = inferPass1GroupSubs(group, candidateFormalGroups, acc.subs, scope, acc.st)
      val groupInit = ArgGroupAcc(Vector.empty, Vector.empty, pass1Subs, acc.st, hadConflict = false)

      val groupRes = group.value.arguments.zipWithIndex.foldLeft(groupInit) { case (gAcc, (arg, argIdx)) =>
        val (attrArg, argType, nextSubs, nextSt, isConflict) = checkCandidateArgument(
          arg, argIdx, groupIdx, applicableCandidates, isMethod, callName, callPos, gAcc.subs, scope, gAcc.st
        )
        ArgGroupAcc(gAcc.attrArgs :+ attrArg, gAcc.argTypes :+ argType, nextSubs, nextSt, gAcc.hadConflict || isConflict)
      }

      val (attrSplat, splatElemType, finalSubs, finalSt) = checkCandidateSplat(
        group.value.splat, group.value.arguments.size, groupIdx, applicableCandidates, isMethod, groupRes.subs, scope, groupRes.st
      )

      val allGroupTypes = splatElemType.fold(groupRes.argTypes)(elem => groupRes.argTypes :+ elem)
      val attrGroup = Attributed[TypedPhase.ArgumentGroup[Attributed]](TypedPhase.ArgumentGroup(groupRes.attrArgs, attrSplat), group.begin, group.end, CoreTypes.UnitT)
      GroupsAcc(acc.attrGroups :+ attrGroup, acc.groupTypes :+ allGroupTypes, finalSubs, finalSt, acc.hadConflict || groupRes.hadConflict)
    }

    (res.attrGroups, res.groupTypes, res.st, res.hadConflict)
  }

  private def checkTypeArgs(typeArgs: Vector[Pos[LinkedPhase.TypeArgument[Pos]]],
                            state: TypeCheckerState): (Vector[Attributed[TypedPhase.TypeArgument[Attributed]]], TypeCheckerState) = {
    case class TypeArgsAcc(attrs: Vector[Attributed[TypedPhase.TypeArgument[Attributed]]], st: TypeCheckerState)
    val res = typeArgs.foldLeft(TypeArgsAcc(Vector.empty, state)) { (acc, ta) =>
      val (tpe, attrTyp, nextSt) = checkTypeIdent(ta.value.typ, acc.st)
      TypeArgsAcc(acc.attrs :+ Attributed[TypedPhase.TypeArgument[Attributed]](TypedPhase.TypeArgument(attrTyp), ta.begin, ta.end, tpe), nextSt)
    }
    (res.attrs, res.st)
  }

  private def prepareTypeArgsAndSubs(candidates: Vector[NativeFunctionDefinition],
                                     typeArgs: Vector[Pos[LinkedPhase.TypeArgument[Pos]]],
                                     attrTypeArgs: Vector[Attributed[TypedPhase.TypeArgument[Attributed]]],
                                     isMethod: Boolean,
                                     begin: CharIndex,
                                     end: CharIndex,
                                     state: TypeCheckerState): TypeArgsResult =
    if (typeArgs.isEmpty) {
      TypeArgsResult.Success(candidates, Map.empty, state)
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
        val err = SemanticError.TypeArgumentArityMismatch(expectedCount, explicitTypes.size)
        val sErr = state.addError(Pos(err, begin, end))
        TypeArgsResult.ArityMismatch(err, sErr)
      } else {
        val filteredCandidates = matchingCandidatesWithSubs.map(_._1)
        val combinedSubs = matchingCandidatesWithSubs.map(_._2).foldLeft(Map.empty[Type.Variable, ProperType[TypeId]])(_ ++ _)
        TypeArgsResult.Success(filteredCandidates, combinedSubs, state)
      }
    }

  private def filterCandidatesAndInferReceiverSubs(candidates: Vector[NativeFunctionDefinition],
                                                   receiverType: Option[ProperType[TypeId]],
                                                   isMethod: Boolean,
                                                   explicitSubs: Map[Type.Variable, ProperType[TypeId]]): (Vector[NativeFunctionDefinition], Map[Type.Variable, ProperType[TypeId]]) =
    receiverType match {
      case Some(recv) if isMethod =>
        val (matchingCandidates, subs) = candidates.foldLeft((Vector.empty[NativeFunctionDefinition], explicitSubs)) {
          case ((cAcc, subsAcc), c) =>
            c.paramGroups.headOption.flatMap(_.params.headOption).flatMap { thisParam =>
              TypeUnification.unify(thisParam.typ, recv, subsAcc, Some(typeUniverse.hierarchy))
            } match {
              case Some(newSubs) => (cAcc :+ c, newSubs)
              case None => (cAcc, subsAcc)
            }
        }
        val applicable = if (matchingCandidates.nonEmpty) matchingCandidates else candidates
        (applicable, subs)
      case _ =>
        (candidates, explicitSubs)
    }

  private def resolveCallOverload(candidates: Vector[NativeFunctionDefinition],
                                  isMethod: Boolean,
                                  receiverType: Option[ProperType[TypeId]],
                                  argTypes: Vector[Vector[ProperType[TypeId]]],
                                  explicitSubs: Map[Type.Variable, ProperType[TypeId]],
                                  expectedType: Option[ProperType[TypeId]],
                                  name: String): Either[SemanticError, (NativeFunctionDefinition, ProperType[TypeId])] = {
    val resolutionResult = receiverType match {
      case Some(recv) =>
        OverloadResolver.resolveMethodCall(
          typeUniverse,
          candidates,
          recv,
          argTypes,
          explicitSubs,
          expectedType
        )
      case None =>
        OverloadResolver.resolveFunctionCall(
          typeUniverse,
          candidates,
          argTypes,
          explicitSubs,
          expectedType
        )
    }

    resolutionResult match {
      case Right(fnDef) =>
        val retType = fnDef.returnType.asInstanceOf[ProperType[TypeId]]
        Right((fnDef, retType))
      case Left(resErr) =>
        val flatArgTypes = argTypes.flatten
        val semErr = toSemanticError(resErr, name, flatArgTypes, receiverType, candidates.size)
        Left(semErr)
    }
  }

  private def attributeResolvedCall(resolution: Either[SemanticError, (NativeFunctionDefinition, ProperType[TypeId])],
                                    isMethod: Boolean,
                                    buildCall: (TypedInfo, ProperType[TypeId]) => Attributed[TypedPhase.Expression[Attributed]],
                                    callBegin: CharIndex,
                                    callEnd: CharIndex,
                                    state: TypeCheckerState): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = resolution match {
    case Right((fnDef, retType)) =>
      val s1 = state.addContexts(fnDef.requireRuntimeContexts)
      val typedInfo = if (isMethod) TypedInfo.MethodCall(fnDef, retType) else TypedInfo.StaticFunctionCall(fnDef, retType)
      val attrCall = buildCall(typedInfo, retType)
      (attrCall, s1)
    case Left(err) =>
      val s1 = state.addError(Pos(err, callBegin, callEnd))
      val typedInfo = TypedInfo.Error(err)
      val attrCall = buildCall(typedInfo, CoreTypes.NothingT)
      (attrCall, s1)
  }

  private def formalParamGroup(candidate: NativeFunctionDefinition,
                               groupIdx: Int,
                               isMethod: Boolean): Option[(Vector[FormalParameter], Option[VariadicParameter])] =
    candidate.paramGroups.lift(groupIdx).map { g =>
      if (isMethod && groupIdx == 0) (g.params.drop(1), g.variadic)
      else (g.params, g.variadic)
    }

  private def formalParamType(candidate: NativeFunctionDefinition,
                              groupIdx: Int,
                              argIdx: Int,
                              isMethod: Boolean): Option[Type[TypeId]] =
    formalParamGroup(candidate, groupIdx, isMethod).flatMap { case (params, variadic) =>
      params.lift(argIdx).map(_.typ).orElse(variadic.map(_.typ))
    }

  private def candidateFormalParamTypes(candidates: Vector[NativeFunctionDefinition],
                                        groupIdx: Int,
                                        paramIdx: Int,
                                        isMethod: Boolean,
                                        subs: Map[Type.Variable, ProperType[TypeId]]): Vector[ProperType[TypeId]] =
    candidates.foldLeft(Vector.empty[ProperType[TypeId]]) { (acc, c) =>
      formalParamType(c, groupIdx, paramIdx, isMethod).fold(acc) { formalType =>
        acc :+ TypeUnification.instantiate(formalType, subs)
      }
    }

  private def unifyLeadingFormal(candidateFormalTypes: Vector[ProperType[TypeId]],
                                 actualType: ProperType[TypeId],
                                 currentSubs: Map[Type.Variable, ProperType[TypeId]]): Map[Type.Variable, ProperType[TypeId]] =
    candidateFormalTypes.headOption match {
      case Some(formalType) =>
        TypeUnification.unify(formalType, actualType, currentSubs, Some(typeUniverse.hierarchy)).getOrElse(currentSubs)
      case None =>
        currentSubs
    }

  private def candidateMatchesSplat(candidate: NativeFunctionDefinition,
                                    args: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                    isMethod: Boolean): Boolean =
    args.zipWithIndex.forall { case (g, groupIdx) =>
      if (g.value.splat.isDefined) {
        formalParamGroup(candidate, groupIdx, isMethod).exists(_._2.isDefined)
      } else {
        true
      }
    }

  private def checkInfixCandidates(candidates: Vector[NativeFunctionDefinition],
                                   nameStr: String,
                                   isMethod: Boolean,
                                   leftAttr: Attributed[TypedPhase.Expression[Attributed]],
                                   operation: Pos[LinkedPhase.Ident],
                                   typeArgs: Vector[Pos[LinkedPhase.TypeArgument[Pos]]],
                                   attrTypeArgs: Vector[Attributed[TypedPhase.TypeArgument[Attributed]]],
                                   right: Pos[LinkedPhase.Expression[Pos]],
                                   begin: CharIndex,
                                   end: CharIndex,
                                   scope: UnifiedScope,
                                   state: TypeCheckerState,
                                   expectedType: Option[ProperType[TypeId]]): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    val leftType = leftAttr.properType
    prepareTypeArgsAndSubs(candidates, typeArgs, attrTypeArgs, isMethod, begin, end, state) match {
      case TypeArgsResult.ArityMismatch(err, sCandidates) =>
        val (rightAttr, s2) = checkExpr(right, scope, sCandidates, None)
        val typedInfo = TypedInfo.Error(err)
        val attrOp = attrIdent(typedInfo, operation.begin, operation.end, CoreTypes.NothingT)
        val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, CoreTypes.NothingT)
        (attr, s2)

      case TypeArgsResult.Success(effectiveCandidates, explicitSubs, sCandidates) =>
        val (applicableCandidates, initialSubs) = filterCandidatesAndInferReceiverSubs(
          effectiveCandidates,
          if (isMethod) Some(leftType) else None,
          isMethod,
          explicitSubs
        )
        val candidateFormalTypes = applicableCandidates.foldLeft(Vector.empty[ProperType[TypeId]]) { (acc, c) =>
          formalParamType(c, 0, if (isMethod) 0 else 1, isMethod).fold(acc) { formalType =>
            acc :+ TypeUnification.instantiate(formalType, initialSubs)
          }
        }
        computeCandidateExpectedType(candidateFormalTypes, right) match {
          case CandidateExpectedTypeResult.DivergentConflict =>
            val (rightAttr, _) = checkExpr(right, scope, TypeCheckerState.empty, None)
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
            val argTypes = if (isMethod) Vector(Vector(rightType)) else Vector(Vector(leftType, rightType))
            val receiverType = if (isMethod) Some(leftType) else None
            val resolution = resolveCallOverload(applicableCandidates, isMethod, receiverType, argTypes, explicitSubs, expectedType, nameStr)
            attributeResolvedCall(
              resolution,
              isMethod,
              (typedInfo, retType) => {
                val attrOp = attrIdent(typedInfo, operation.begin, operation.end, retType)
                Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, retType)
              },
              begin,
              end,
              s2
            )
        }
    }
  }

  private def checkStandardCandidates(candidates: Vector[NativeFunctionDefinition],
                                      nameStr: String,
                                      isMethod: Boolean,
                                      receiverType: Option[ProperType[TypeId]],
                                      buildTarget: (TypedInfo, ProperType[TypeId]) => Attributed[TypedPhase.Expression[Attributed]],
                                      typeArgs: Vector[Pos[LinkedPhase.TypeArgument[Pos]]],
                                      attrTypeArgs: Vector[Attributed[TypedPhase.TypeArgument[Attributed]]],
                                      args: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                      begin: CharIndex,
                                      end: CharIndex,
                                      scope: UnifiedScope,
                                      state: TypeCheckerState,
                                      expectedType: Option[ProperType[TypeId]]): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) =
    prepareTypeArgsAndSubs(candidates, typeArgs, attrTypeArgs, isMethod, begin, end, state) match {
      case TypeArgsResult.ArityMismatch(err, sCandidates) =>
        val (attrArgs, _, sArgs) = checkArgumentGroups(args, scope, sCandidates)
        val typedInfo = TypedInfo.Error(err)
        val attrTarget = buildTarget(typedInfo, CoreTypes.NothingT)
        val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
        (attr, sArgs)

      case TypeArgsResult.Success(effectiveCandidates, explicitSubs, sCandidates) =>
        val (candidatePool, _) = filterCandidatesAndInferReceiverSubs(effectiveCandidates, receiverType, isMethod, explicitSubs)
        val splatCandidates = candidatePool.filter(c => candidateMatchesSplat(c, args, isMethod))
        val (attrArgs, argTypes, sArgs, hadConflict) = checkArgumentGroupsWithCandidates(
          args,
          splatCandidates,
          isMethod,
          receiverType,
          scope,
          sCandidates,
          explicitSubs,
          Some(nameStr),
          Some((begin, end))
        )
        if (hadConflict) {
          val err = SemanticError.AmbiguousCall(nameStr, candidatePool.size)
          val typedInfo = TypedInfo.Error(err)
          val attrTarget = buildTarget(typedInfo, CoreTypes.NothingT)
          val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
          (attr, sArgs)
        } else {
          val resolution = resolveCallOverload(splatCandidates, isMethod, receiverType, argTypes, explicitSubs, expectedType, nameStr)
          attributeResolvedCall(
            resolution,
            isMethod,
            (typedInfo, retType) => {
              val attrTarget = buildTarget(typedInfo, retType)
              Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, retType)
            },
            begin,
            end,
            sArgs
          )
        }
    }

  private def checkFunctionValueCall(attrTarget: Attributed[TypedPhase.Expression[Attributed]],
                                     targetType: ProperType[TypeId],
                                     args: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                     attrTypeArgs: Vector[Attributed[TypedPhase.TypeArgument[Attributed]]],
                                     begin: CharIndex,
                                     end: CharIndex,
                                     scope: UnifiedScope,
                                     state: TypeCheckerState,
                                     fnName: String): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = targetType match {
    case Type.Function(paramTypes, resultType) =>
      val (attrArgs, argTypes, s2) = checkArgumentGroupsWithExpected(args, paramTypes, scope, state)
      val flatArgTypes = argTypes.flatten
      val hasSplat = args.exists(_.value.splat.isDefined)
      val s3 = if (hasSplat || paramTypes.size != flatArgTypes.size) {
        s2.addError(Pos(SemanticError.NoSuchFunction(fnName, flatArgTypes), begin, end))
      } else {
        paramTypes.zip(flatArgTypes).foldLeft(s2) { case (accSt, (expected, actual)) =>
          if (!typeUniverse.hierarchy.isSubtype(actual, expected)) {
            accSt.addError(Pos(SemanticError.TypeMismatch(expected, actual), begin, end))
          } else {
            accSt
          }
        }
      }
      val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, resultType)
      (attr, s3)
    case nonCallable =>
      val (attrArgs, _, s2) = checkArgumentGroups(args, scope, state)
      val s3 = s2.addError(Pos(SemanticError.NotCallable(nonCallable), begin, end))
      val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
      (attr, s3)
  }
}

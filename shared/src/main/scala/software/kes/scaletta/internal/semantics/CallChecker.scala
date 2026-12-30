package software.kes.scaletta.internal.semantics

import software.kes.scaletta.api._
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.builtins.{MethodResolver, NativeFunctionDefinition, OverloadResolver}
import software.kes.scaletta.internal.library.standard.CommonMethodNames
import software.kes.scaletta.internal.reporting.{CharIndex, Pos}
import software.kes.scaletta.internal.runtime.CoreTypes
import software.kes.scaletta.internal.semantics.SemanticHelpers._
import software.kes.scaletta.internal.symbols.{SignatureQuery, SignatureQueryParameter}
import software.kes.scaletta.internal.types.{TypeUnification, TypeUniverse}

import scala.annotation.tailrec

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

  final case class ArgumentAlignment(expectedTypes: Vector[Option[ProperType[TypeId]]],
                                     winnerFixed: Vector[Option[Int]],
                                     variadicPositionalIndices: Vector[Int],
                                     errors: Vector[Pos[SemanticError]])
}

final class CallChecker private[semantics](typeUniverse: TypeUniverse,
                                           methodResolver: MethodResolver,
                                           seqConstructor: Option[Type.Constructor[TypeId]],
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
    operation.value match {
      case LinkedInfo.MethodCandidates(nameStr, _, candidates) if nameStr.endsWith(":") =>
        val (attrTypeArgs, sTypeArgs) = checkTypeArgs(typeArgs, state)
        checkRightAssocInfixCandidates(candidates, nameStr, left, operation, typeArgs, attrTypeArgs, right, begin, end, scope, sTypeArgs, expectedType)

      case LinkedInfo.MethodCandidates(nameStr, _, candidates) =>
        val (leftAttr, s1) = checkExpr(left, scope, state, None)
        val (attrTypeArgs, sTypeArgs) = checkTypeArgs(typeArgs, s1)
        checkInfixCandidates(candidates, nameStr, isMethod = true, leftAttr, operation, typeArgs, attrTypeArgs, right, begin, end, scope, sTypeArgs, expectedType)

      case LinkedInfo.StaticFunctionCandidates(nameStr, _, candidates) =>
        val (leftAttr, s1) = checkExpr(left, scope, state, None)
        val (attrTypeArgs, sTypeArgs) = checkTypeArgs(typeArgs, s1)
        checkInfixCandidates(candidates, nameStr, isMethod = false, leftAttr, operation, typeArgs, attrTypeArgs, right, begin, end, scope, sTypeArgs, expectedType)

      case other =>
        val (leftAttr, s1) = checkExpr(left, scope, state, None)
        val (attrTypeArgs, sTypeArgs) = checkTypeArgs(typeArgs, s1)
        val (rightAttr, sRight) = checkExpr(right, scope, sTypeArgs, None)
        val isRightAssoc = other match {
          case LinkedInfo.Error(SemanticError.NoSuchMethod(_, opName, _)) => opName.endsWith(":")
          case LinkedInfo.Error(SemanticError.NoSuchFunction(opName, _)) => opName.endsWith(":")
          case _ => false
        }
        val receiverErrorOpt = if (isRightAssoc) errorFromExpression(rightAttr) else errorFromExpression(leftAttr)
        val err = receiverErrorOpt.fold[SemanticError](other match {
          case LinkedInfo.Error(SemanticError.NoSuchMethod(_, opName, _)) =>
            if (opName.endsWith(":")) SemanticError.NoSuchMethod(rightAttr.properType, opName, Vector(leftAttr.properType))
            else SemanticError.NoSuchMethod(leftAttr.properType, opName, Vector(rightAttr.properType))
          case LinkedInfo.Error(SemanticError.NoSuchFunction(opName, _)) =>
            if (opName.endsWith(":")) SemanticError.NoSuchMethod(rightAttr.properType, opName, Vector(leftAttr.properType))
            else SemanticError.NoSuchMethod(leftAttr.properType, opName, Vector(rightAttr.properType))
          case LinkedInfo.Error(e) => e
          case _ => SemanticError.UnknownIdentifier(other.toString)
        })(identity)
        buildErrorCallInfixChecked(leftAttr, operation, attrTypeArgs, rightAttr, begin, end, err, sRight, reportError = receiverErrorOpt.isEmpty)
    }
  }

  private def candidateMatchesArity(c: NativeFunctionDefinition,
                                    args: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]]): Boolean = {
    if (c.paramGroups.isEmpty) {
      args.isEmpty || (args.size == 1 && args.head.value.arguments.isEmpty && args.head.value.splat.isEmpty)
    } else if (args.isEmpty && c.paramGroups.size == 1 && c.paramGroups.head.params.isEmpty && c.paramGroups.head.variadic.isEmpty) {
      true
    } else if (c.paramGroups.size == args.size) {
      c.paramGroups.zip(args).forall { case (pg, g) =>
        val argCount = g.value.arguments.size
        pg.variadic match {
          case Some(_) =>
            if (argCount >= pg.params.size || g.value.splat.isDefined) true
            else pg.params.drop(argCount).forall(_.default.isDefined)
          case None =>
            if (g.value.splat.isDefined) false
            else if (argCount == pg.params.size) true
            else argCount < pg.params.size && pg.params.drop(argCount).forall(_.default.isDefined)
        }
      }
    } else {
      false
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
        def buildRefTarget(typedInfo: TypedInfo, tpe: ProperType[TypeId]): Attributed[TypedPhase.Expression[Attributed]] = {
          val attrId = attrIdent(typedInfo, id.begin, id.end, tpe)
          Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Reference(attrId), target.begin, target.end, tpe)
        }

        id.value match {
          case LinkedInfo.StaticFunctionCandidates(name, _, candidates) =>
            if (typeArgs.nonEmpty || candidates.exists(c => candidateMatchesArity(c, args)) || !candidates.exists(c => candidateMatchesArity(c, Vector.empty))) {
              checkStandardCandidates(
                candidates,
                name,
                isMethod = false,
                receiverType = None,
                buildRefTarget,
                typeArgs,
                attrTypeArgs,
                args,
                begin,
                end,
                id.begin,
                id.end,
                scope,
                s1,
                expectedType
              )
            } else {
              val (attrTarget, sTarget) = checkExpr(target, scope, s1, None)
              val targetType = attrTarget.properType
              checkFunctionValueCall(attrTarget, targetType, typeArgs, attrTypeArgs, args, begin, end, scope, sTarget, name, None, expectedType)
            }

          case LinkedInfo.MethodCandidates(name, _, candidates) =>
            checkStandardCandidates(
              candidates,
              name,
              isMethod = true,
              receiverType = None,
              buildRefTarget,
              typeArgs,
              attrTypeArgs,
              args,
              begin,
              end,
              id.begin,
              id.end,
              scope,
              s1,
              expectedType
            )

          case LinkedInfo.Local(depth, slot, name, kind) =>
            scope.lookup(name) match {
              case Some((foundDepth, binding)) =>
                val tpe = binding.tpe.fold[ProperType[TypeId]](CoreTypes.AnyT)(identity)
                val typedInfo = binding.errorOpt.fold[TypedInfo](TypedInfo.Local(foundDepth, binding.slot, name, binding.kind, tpe))(TypedInfo.Error)
                val attrTarget = buildRefTarget(typedInfo, tpe)
                checkFunctionValueCall(attrTarget, tpe, typeArgs, attrTypeArgs, args, begin, end, scope, s1, name, binding.signature, expectedType)
              case None =>
                val err = SemanticError.UnknownIdentifier(name)
                buildErrorCallStandard(buildRefTarget, attrTypeArgs, args, begin, end, err, id.begin, id.end, scope, s1)
            }

          case LinkedInfo.Error(SemanticError.NoSuchFunction(name, _)) =>
            buildErrorCallStandardWithArgTypes(
              buildRefTarget,
              attrTypeArgs,
              args,
              begin,
              end,
              argTypes => SemanticError.NoSuchFunction(name, argTypes.flatten),
              id.begin,
              id.end,
              scope,
              s1
            )

          case other =>
            val err = other match {
              case LinkedInfo.Error(e) => e
              case _ => SemanticError.UnknownIdentifier(other.toString)
            }
            buildErrorCallStandard(buildRefTarget, attrTypeArgs, args, begin, end, err, id.begin, id.end, scope, s1)
        }

      case LinkedPhase.Select(qualifier, nameIdent) =>
        val (qualAttr, sQual) = nameIdent.value match {
          case LinkedInfo.StaticFunctionCandidates(_, _, _) =>
            (attrNamespaceQualifier(qualifier), s1)
          case _ =>
            checkExpr(qualifier, scope, s1, None)
        }
        val qualType = qualAttr.properType

        def buildSelectTarget(typedInfo: TypedInfo, tpe: ProperType[TypeId]): Attributed[TypedPhase.Expression[Attributed]] = {
          val attrName = attrIdent(typedInfo, nameIdent.begin, nameIdent.end, tpe)
          Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(qualAttr, attrName), target.begin, target.end, tpe)
        }

        errorFromExpression(qualAttr) match {
          case Some(err) =>
            buildFailedCallStandard(buildSelectTarget, attrTypeArgs, args, begin, end, err, scope, sQual)
          case None =>
            nameIdent.value match {
              case LinkedInfo.MethodCandidates(nameStr, _, candidates) =>
                checkStandardCandidates(
                  candidates,
                  nameStr,
                  isMethod = true,
                  receiverType = Some(qualType),
                  buildSelectTarget,
                  typeArgs,
                  attrTypeArgs,
                  args,
                  begin,
                  end,
                  nameIdent.begin,
                  nameIdent.end,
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
                    buildSelectTarget,
                    typeArgs,
                    attrTypeArgs,
                    args,
                    begin,
                    end,
                    nameIdent.begin,
                    nameIdent.end,
                    scope,
                    sQual,
                    expectedType
                  )
                } else {
                  buildErrorCallStandardWithArgTypes(
                    buildSelectTarget,
                    attrTypeArgs,
                    args,
                    begin,
                    end,
                    argTypes => SemanticError.NoSuchMethod(qualType, nameStr, argTypes.flatten),
                    nameIdent.begin,
                    nameIdent.end,
                    scope,
                    sQual
                  )
                }

              case LinkedInfo.StaticFunctionCandidates(nameStr, _, candidates) =>
                if (typeArgs.nonEmpty || candidates.exists(c => candidateMatchesArity(c, args)) || !candidates.exists(c => candidateMatchesArity(c, Vector.empty))) {
                  checkStandardCandidates(
                    candidates,
                    nameStr,
                    isMethod = false,
                    receiverType = None,
                    buildSelectTarget,
                    typeArgs,
                    attrTypeArgs,
                    args,
                    begin,
                    end,
                    nameIdent.begin,
                    nameIdent.end,
                    scope,
                    sQual,
                    expectedType
                  )
                } else {
                  val (attrTarget, sTarget) = checkExpr(target, scope, s1, None)
                  val targetType = attrTarget.properType
                  checkFunctionValueCall(attrTarget, targetType, typeArgs, attrTypeArgs, args, begin, end, scope, sTarget, nameStr, None, expectedType)
                }

              case LinkedInfo.Error(SemanticError.NoSuchMethod(_, nameStr, _)) =>
                buildErrorCallStandardWithArgTypes(
                  buildSelectTarget,
                  attrTypeArgs,
                  args,
                  begin,
                  end,
                  argTypes => SemanticError.NoSuchMethod(qualType, nameStr, argTypes.flatten),
                  nameIdent.begin,
                  nameIdent.end,
                  scope,
                  sQual
                )

              case LinkedInfo.Error(SemanticError.NoSuchFunction(nameStr, _)) =>
                buildErrorCallStandardWithArgTypes(
                  buildSelectTarget,
                  attrTypeArgs,
                  args,
                  begin,
                  end,
                  argTypes => SemanticError.NoSuchMethod(qualType, nameStr, argTypes.flatten),
                  nameIdent.begin,
                  nameIdent.end,
                  scope,
                  sQual
                )

              case other =>
                val err = other match {
                  case LinkedInfo.Error(e) => e
                  case _ => SemanticError.UnknownIdentifier(other.toString)
                }
                buildErrorCallStandard(buildSelectTarget, attrTypeArgs, args, begin, end, err, nameIdent.begin, nameIdent.end, scope, sQual)
            }
        }

      case other =>
        val (attrTarget, sTarget) = checkExpr(target, scope, s1, None)
        val targetType = attrTarget.properType
        checkFunctionValueCall(attrTarget, targetType, typeArgs, attrTypeArgs, args, begin, end, scope, sTarget, "<function>", None, expectedType)
    }
  }

  private def buildErrorCallInfixChecked(leftAttr: Attributed[TypedPhase.Expression[Attributed]],
                                         operation: Pos[LinkedPhase.Ident],
                                         attrTypeArgs: Vector[Attributed[TypedPhase.TypeArgument[Attributed]]],
                                         rightAttr: Attributed[TypedPhase.Expression[Attributed]],
                                         begin: CharIndex,
                                         end: CharIndex,
                                         err: SemanticError,
                                         state: TypeCheckerState,
                                         reportError: Boolean = true): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    val sFinal = if (reportError) state.addError(Pos(err, operation.begin, operation.end)) else state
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

  private def buildFailedCallStandard(targetBuilder: (TypedInfo, ProperType[TypeId]) => Attributed[TypedPhase.Expression[Attributed]],
                                      attrTypeArgs: Vector[Attributed[TypedPhase.TypeArgument[Attributed]]],
                                      args: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                      begin: CharIndex,
                                      end: CharIndex,
                                      err: SemanticError,
                                      scope: UnifiedScope,
                                      state: TypeCheckerState): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    val (attrArgs, _, sArgs) = checkArgumentGroups(args, scope, state)
    val attrTarget = targetBuilder(TypedInfo.Error(err), CoreTypes.NothingT)
    val attr = Attributed[TypedPhase.Expression[Attributed]](
      TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs),
      begin,
      end,
      CoreTypes.NothingT
    )
    (attr, sArgs)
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

  private def extractIdentName(ident: LinkedInfo): String = ident match {
    case LinkedInfo.Local(_, _, name, _) => name
    case LinkedInfo.FieldSite(name) => name
    case LinkedInfo.MethodCandidates(name, _, _) => name
    case LinkedInfo.StaticFunctionCandidates(name, _, _) => name
    case LinkedInfo.AmbiguousName(name, _) => name
    case LinkedInfo.Error(SemanticError.UnknownIdentifier(name)) => name
    case LinkedInfo.Error(SemanticError.ForwardReference(name)) => name
    case LinkedInfo.Error(SemanticError.RecursiveReference(name)) => name
    case LinkedInfo.Error(SemanticError.DuplicateDefinition(name)) => name
    case _ => ident.toString
  }

  private def attrArgument(attrVal: Attributed[TypedPhase.Expression[Attributed]],
                           nameOpt: Option[Pos[LinkedPhase.Ident]],
                           begin: CharIndex,
                           end: CharIndex): Attributed[TypedPhase.Argument[Attributed]] = {
    val attrName = nameOpt.map { n =>
      val nameStr = extractIdentName(n.value)
      attrIdent(TypedInfo.FieldAccess(nameStr, attrVal.properType), n.begin, n.end, attrVal.properType)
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
        errorFromExpression(attrVal) match {
          case Some(_) =>
            (attrSplatArg, Some(CoreTypes.NothingT), nextSt)
          case None =>
            val errSt = nextSt.addError(Pos(SemanticError.SplatNonCollection(attrVal.properType), splat.begin, splat.end))
            (attrSplatArg, Some(CoreTypes.NothingT), errSt)
        }
    }
  }

  private def checkArgumentWithExpected(arg: Pos[LinkedPhase.Expression[Pos]],
                                        expectedType: Option[ProperType[TypeId]],
                                        scope: UnifiedScope,
                                        state: TypeCheckerState): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) =
    checkExpr(arg, scope, state, expectedType)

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
      case LinkedPhase.Conditional(_, thenBranch, elseBranch) =>
        isUnascribedLambda(thenBranch) || isUnascribedLambda(elseBranch)
      case LinkedPhase.Block(_, result) =>
        isUnascribedLambda(result)
      case LinkedPhase.Match(_, cases) =>
        cases.exists(c => isUnascribedLambda(c.value.body))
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
          if (isUnascribedLambda(arg.value.value)) {
            subsAcc
          } else {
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
            if (isUnascribedLambda(arg.value.value)) {
              accTypes
            } else {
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
      (rawAttr, state)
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
                                                explicitSubs: Map[Type.Variable, ProperType[TypeId]] = Map.empty): (Vector[Attributed[TypedPhase.ArgumentGroup[Attributed]]], Vector[Vector[ProperType[TypeId]]], TypeCheckerState, Boolean) = {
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
          arg, argIdx, groupIdx, applicableCandidates, isMethod, gAcc.subs, scope, gAcc.st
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
        val sErr = state.addError(Pos(err, typeArgs.head.begin, typeArgs.last.end))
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
      val s1 = state.addContexts(fnDef.requiredContexts)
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
    if (candidateFormalTypes.nonEmpty && candidateFormalTypes.forall(_ == candidateFormalTypes.head)) {
      TypeUnification.unify(candidateFormalTypes.head, actualType, currentSubs, Some(typeUniverse.hierarchy)).getOrElse(currentSubs)
    } else {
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

  private def resolveAndAttributeCandidateCall(candidates: Vector[NativeFunctionDefinition],
                                               nameStr: String,
                                               isMethod: Boolean,
                                               receiverType: Option[ProperType[TypeId]],
                                               argTypes: Vector[Vector[ProperType[TypeId]]],
                                               explicitSubs: Map[Type.Variable, ProperType[TypeId]],
                                               expectedType: Option[ProperType[TypeId]],
                                               buildCall: (TypedInfo, ProperType[TypeId]) => Attributed[TypedPhase.Expression[Attributed]],
                                               hadConflict: Boolean,
                                               candidatePoolSize: Int,
                                               callBegin: CharIndex,
                                               callEnd: CharIndex,
                                               state: TypeCheckerState): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) =
    if (hadConflict) {
      val err = SemanticError.AmbiguousCall(nameStr, candidatePoolSize)
      val typedInfo = TypedInfo.Error(err)
      val attrCall = buildCall(typedInfo, CoreTypes.NothingT)
      val sErr = state.addError(Pos(err, callBegin, callEnd))
      (attrCall, sErr)
    } else {
      val resolution = resolveCallOverload(candidates, isMethod, receiverType, argTypes, explicitSubs, expectedType, nameStr)
      attributeResolvedCall(resolution, isMethod, buildCall, callBegin, callEnd, state)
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
    prepareTypeArgsAndSubs(candidates, typeArgs, attrTypeArgs, isMethod, state) match {
      case TypeArgsResult.ArityMismatch(err, sCandidates) =>
        val (rightAttr, s2) = checkExpr(right, scope, sCandidates, None)
        val typedInfo = TypedInfo.Error(err)
        val attrOp = attrIdent(typedInfo, operation.begin, operation.end, CoreTypes.NothingT)
        val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, CoreTypes.NothingT)
        (attr, s2)

      case TypeArgsResult.Success(effectiveCandidates, explicitSubs, sCandidates) =>
        errorFromExpression(leftAttr) match {
          case Some(err) if isMethod =>
            val (rightAttr, sRight) = checkExpr(right, scope, sCandidates, None)
            buildErrorCallInfixChecked(leftAttr, operation, attrTypeArgs, rightAttr, begin, end, err, sRight, reportError = false)
          case _ =>
            val receiverType = if (isMethod) Some(leftType) else None
            val (applicableCandidates, initialSubs) = filterCandidatesAndInferReceiverSubs(
              effectiveCandidates,
              receiverType,
              isMethod,
              explicitSubs
            )
            val paramIdx = if (isMethod) 0 else 1
            val candidateFormalTypes = candidateFormalParamTypes(applicableCandidates, 0, paramIdx, isMethod, initialSubs)
            val expectedResult = computeCandidateExpectedType(candidateFormalTypes, right)
            val isConflict = expectedResult match {
              case CandidateExpectedTypeResult.DivergentConflict => true
              case _ => false
            }
            val (rightAttr, s2) = if (isConflict) {
              checkExpr(right, scope, sCandidates, None)
            } else {
              val expectedRightType = expectedResult match {
                case CandidateExpectedTypeResult.Expected(expT) => Some(expT)
                case _ => None
              }
              checkArgumentWithExpected(right, expectedRightType, scope, sCandidates)
            }
            val rightType = rightAttr.properType
            val argTypes = if (isMethod) Vector(Vector(rightType)) else Vector(Vector(leftType, rightType))

            resolveAndAttributeCandidateCall(
              applicableCandidates,
              nameStr,
              isMethod,
              receiverType,
              argTypes,
              explicitSubs,
              expectedType,
              (typedInfo, retType) => {
                val attrOp = attrIdent(typedInfo, operation.begin, operation.end, retType)
                Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, retType)
              },
              isConflict,
              applicableCandidates.size,
              operation.begin,
              operation.end,
              s2
            )
        }
    }
  }

  private def checkRightAssocInfixCandidates(candidates: Vector[NativeFunctionDefinition],
                                             nameStr: String,
                                             left: Pos[LinkedPhase.Expression[Pos]],
                                             operation: Pos[LinkedPhase.Ident],
                                             typeArgs: Vector[Pos[LinkedPhase.TypeArgument[Pos]]],
                                             attrTypeArgs: Vector[Attributed[TypedPhase.TypeArgument[Attributed]]],
                                             right: Pos[LinkedPhase.Expression[Pos]],
                                             begin: CharIndex,
                                             end: CharIndex,
                                             scope: UnifiedScope,
                                             state: TypeCheckerState,
                                             expectedType: Option[ProperType[TypeId]]): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    prepareTypeArgsAndSubs(candidates, typeArgs, attrTypeArgs, isMethod = true, state) match {
      case TypeArgsResult.ArityMismatch(err, sCandidates) =>
        val (rightAttr, s1) = checkExpr(right, scope, sCandidates, None)
        val (leftAttr, s2) = checkExpr(left, scope, s1, None)
        val typedInfo = TypedInfo.Error(err)
        val attrOp = attrIdent(typedInfo, operation.begin, operation.end, CoreTypes.NothingT)
        val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, CoreTypes.NothingT)
        (attr, s2)

      case TypeArgsResult.Success(effectiveCandidates, explicitSubs, sCandidates) =>
        val (rightAttr, sRight) = checkExpr(right, scope, sCandidates, None)
        errorFromExpression(rightAttr) match {
          case Some(err) =>
            val (leftAttr, sLeft) = checkExpr(left, scope, sRight, None)
            buildErrorCallInfixChecked(leftAttr, operation, attrTypeArgs, rightAttr, begin, end, err, sLeft, reportError = false)
          case None =>
            val rightType = rightAttr.properType
            val receiverType = Some(rightType)
            val (applicableCandidates, initialSubs) = filterCandidatesAndInferReceiverSubs(
              effectiveCandidates,
              receiverType,
              isMethod = true,
              explicitSubs
            )
            val candidateFormalTypes = candidateFormalParamTypes(applicableCandidates, 0, 0, isMethod = true, initialSubs)
            val expectedResult = computeCandidateExpectedType(candidateFormalTypes, left)
            val isConflict = expectedResult match {
              case CandidateExpectedTypeResult.DivergentConflict => true
              case _ => false
            }
            val (leftAttr, sLeft) = if (isConflict) {
              checkExpr(left, scope, sRight, None)
            } else {
              val expectedLeftType = expectedResult match {
                case CandidateExpectedTypeResult.Expected(expT) => Some(expT)
                case _ => None
              }
              checkArgumentWithExpected(left, expectedLeftType, scope, sRight)
            }
            val leftType = leftAttr.properType
            val argTypes = Vector(Vector(leftType))

            resolveAndAttributeCandidateCall(
              applicableCandidates,
              nameStr,
              isMethod = true,
              receiverType,
              argTypes,
              explicitSubs,
              expectedType,
              (typedInfo, retType) => {
                val attrOp = attrIdent(typedInfo, operation.begin, operation.end, retType)
                Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Infix(leftAttr, attrOp, attrTypeArgs, rightAttr), begin, end, retType)
              },
              isConflict,
              applicableCandidates.size,
              operation.begin,
              operation.end,
              sLeft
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
                                      errBegin: CharIndex,
                                      errEnd: CharIndex,
                                      scope: UnifiedScope,
                                      state: TypeCheckerState,
                                      expectedType: Option[ProperType[TypeId]]): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) =
    prepareTypeArgsAndSubs(candidates, typeArgs, attrTypeArgs, isMethod, state) match {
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
          explicitSubs
        )
        resolveAndAttributeCandidateCall(
          splatCandidates,
          nameStr,
          isMethod,
          receiverType,
          argTypes,
          explicitSubs,
          expectedType,
          (typedInfo, retType) => {
            val attrTarget = buildTarget(typedInfo, retType)
            Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, retType)
          },
          hadConflict,
          candidatePool.size,
          errBegin,
          errEnd,
          sArgs
        )
    }

  private def alignArgumentGroup(group: Pos[LinkedPhase.ArgumentGroup[Pos]],
                                 paramGroup: CallParamGroup,
                                 targetName: String,
                                 callBegin: CharIndex,
                                 callEnd: CharIndex): ArgumentAlignment = {
    val fixedFormals = paramGroup.parameters
    val nFixed = fixedFormals.size
    val suppliedArgs = group.value.arguments

    val leadingUnnamedCount = suppliedArgs.takeWhile(_.value.name.isEmpty).size

    final case class ScanAcc(winnerFixed: Vector[Option[Int]],
                             variadicPositionalIndices: Vector[Int],
                             expectedTypes: Vector[Option[ProperType[TypeId]]],
                             errors: Vector[Pos[SemanticError]],
                             seenNamed: Boolean)

    val initAcc = ScanAcc(
      winnerFixed = Vector.fill(nFixed)(None),
      variadicPositionalIndices = Vector.empty,
      expectedTypes = Vector.empty,
      errors = Vector.empty,
      seenNamed = false
    )

    val scanned = suppliedArgs.zipWithIndex.foldLeft(initAcc) { case (acc, (arg, argIdx)) =>
      arg.value.name match {
        case None =>
          if (!acc.seenNamed) {
            if (argIdx < nFixed) {
              acc.copy(
                winnerFixed = acc.winnerFixed.updated(argIdx, Some(argIdx)),
                expectedTypes = acc.expectedTypes :+ Some(fixedFormals(argIdx).tpe)
              )
            } else {
              paramGroup.variadic match {
                case Some(v) =>
                  acc.copy(
                    variadicPositionalIndices = acc.variadicPositionalIndices :+ argIdx,
                    expectedTypes = acc.expectedTypes :+ Some(v.tpe)
                  )
                case None =>
                  val newErrors = if (argIdx == nFixed) {
                    acc.errors :+ Pos[SemanticError](SemanticError.TooManyArguments(targetName, nFixed, leadingUnnamedCount), arg.begin, arg.end)
                  } else {
                    acc.errors
                  }
                  acc.copy(
                    expectedTypes = acc.expectedTypes :+ None,
                    errors = newErrors
                  )
              }
            }
          } else {
            acc.copy(
              expectedTypes = acc.expectedTypes :+ None,
              errors = acc.errors :+ Pos(SemanticError.PositionalAfterNamed(), arg.begin, arg.end)
            )
          }

        case Some(nameIdent) =>
          val paramName = extractIdentName(nameIdent.value)
          val formalIdx = fixedFormals.indexWhere(_.name == paramName)
          if (formalIdx < 0) {
            acc.copy(
              expectedTypes = acc.expectedTypes :+ None,
              errors = acc.errors :+ Pos(SemanticError.UnknownParameterName(paramName, targetName), nameIdent.begin, nameIdent.end),
              seenNamed = true
            )
          } else {
            acc.winnerFixed(formalIdx) match {
              case Some(_) =>
                acc.copy(
                  expectedTypes = acc.expectedTypes :+ Some(fixedFormals(formalIdx).tpe),
                  errors = acc.errors :+ Pos(SemanticError.DuplicateArgument(paramName), arg.begin, arg.end),
                  seenNamed = true
                )
              case None =>
                acc.copy(
                  winnerFixed = acc.winnerFixed.updated(formalIdx, Some(argIdx)),
                  expectedTypes = acc.expectedTypes :+ Some(fixedFormals(formalIdx).tpe),
                  seenNamed = true
                )
            }
          }
      }
    }

    val missingErrors = fixedFormals.indices.foldLeft(scanned.errors) { (errs, k) =>
      if (scanned.winnerFixed(k).isEmpty && fixedFormals(k).default.isEmpty) {
        errs :+ Pos(SemanticError.MissingArgument(fixedFormals(k).name, targetName), callBegin, callEnd)
      } else {
        errs
      }
    }

    ArgumentAlignment(
      expectedTypes = scanned.expectedTypes,
      winnerFixed = scanned.winnerFixed,
      variadicPositionalIndices = scanned.variadicPositionalIndices,
      errors = missingErrors
    )
  }

  @tailrec
  private def unwrapFunctionType(tpe: ProperType[TypeId], levels: Int): ProperType[TypeId] = {
    if (levels <= 0) tpe
    else tpe match {
      case Type.Function(_, res) => unwrapFunctionType(res, levels - 1)
      case other => other
    }
  }

  private def checkSignatureCall(attrTarget: Attributed[TypedPhase.Expression[Attributed]],
                                 targetType: Type.Function[TypeId],
                                 signature: CallSignature,
                                 args: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                 attrTypeArgs: Vector[Attributed[TypedPhase.TypeArgument[Attributed]]],
                                 begin: CharIndex,
                                 end: CharIndex,
                                 scope: UnifiedScope,
                                 state: TypeCheckerState,
                                 targetName: String,
                                 expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    val formalGroups = signature.groups
    val numFormalGroups = formalGroups.size
    val numSuppliedGroups = args.size

    val groupsToCheckCount = Math.min(numSuppliedGroups, numFormalGroups)

    final case class GroupsAcc(attrGroups: Vector[Attributed[TypedPhase.ArgumentGroup[Attributed]]],
                               st: TypeCheckerState)
    val initGroupsAcc = GroupsAcc(Vector.empty, state)

    val checkedSigGroups = (0 until groupsToCheckCount).foldLeft(initGroupsAcc) { (gAcc, groupIdx) =>
      val argGroup = args(groupIdx)
      val formalGroup = formalGroups(groupIdx)

      val alignment = alignArgumentGroup(argGroup, formalGroup, targetName, begin, end)
      val stWithAlignmentErrors = alignment.errors.foldLeft(gAcc.st) { (st, err) =>
        st.addError(err)
      }

      final case class ArgsAcc(attrArgs: Vector[Attributed[TypedPhase.Argument[Attributed]]],
                               st: TypeCheckerState)
      val initArgsAcc = ArgsAcc(Vector.empty, stWithAlignmentErrors)

      val argsChecked = argGroup.value.arguments.zipWithIndex.foldLeft(initArgsAcc) { case (aAcc, (arg, argIdx)) =>
        val expType = alignment.expectedTypes(argIdx)
        val (attrVal, nextSt) = checkArgumentWithExpected(arg.value.value, expType, scope, aAcc.st)
        val attrArg = attrArgument(attrVal, arg.value.name, arg.begin, arg.end)
        ArgsAcc(aAcc.attrArgs :+ attrArg, nextSt)
      }

      val (attrSplatOpt, splatElemTypeOpt, stAfterSplat) = argGroup.value.splat match {
        case Some(splat) =>
          val (attrSplatArg, elemType, nextSt) = checkSplatArgument(splat, scope, argsChecked.st)
          (Some(attrSplatArg), elemType, nextSt)
        case None =>
          (None, None, argsChecked.st)
      }

      val stAfterFixedSubtypes = formalGroup.parameters.indices.foldLeft(stAfterSplat) { (st, k) =>
        alignment.winnerFixed(k) match {
          case Some(argIdx) =>
            val argExpr = argsChecked.attrArgs(argIdx).value.value
            val actualType = argExpr.properType
            val expectedType = formalGroup.parameters(k).tpe
            if (!typeUniverse.hierarchy.isSubtype(actualType, expectedType)) {
              st.addError(Pos(SemanticError.TypeMismatch(expectedType, actualType), argExpr.begin, argExpr.end))
            } else {
              st
            }
          case None =>
            st
        }
      }

      val stAfterVariadicSubtypes = formalGroup.variadic match {
        case Some(v) =>
          val stExtras = alignment.variadicPositionalIndices.foldLeft(stAfterFixedSubtypes) { (st, argIdx) =>
            val argExpr = argsChecked.attrArgs(argIdx).value.value
            val actualType = argExpr.properType
            if (!typeUniverse.hierarchy.isSubtype(actualType, v.tpe)) {
              st.addError(Pos(SemanticError.TypeMismatch(v.tpe, actualType), argExpr.begin, argExpr.end))
            } else {
              st
            }
          }
          splatElemTypeOpt.fold(stExtras) { elemType =>
            if (!typeUniverse.hierarchy.isSubtype(elemType, v.tpe)) {
              val (splatBegin, splatEnd) = argGroup.value.splat.fold((begin, end))(s => (s.begin, s.end))
              stExtras.addError(Pos(SemanticError.TypeMismatch(v.tpe, elemType), splatBegin, splatEnd))
            } else {
              stExtras
            }
          }
        case None =>
          argGroup.value.splat match {
            case Some(_) =>
              val allArgTypes = argsChecked.attrArgs.map(_.properType) ++ splatElemTypeOpt.toVector
              stAfterFixedSubtypes.addError(Pos(SemanticError.NoSuchFunction(targetName, allArgTypes), attrTarget.begin, attrTarget.end))
            case None =>
              stAfterFixedSubtypes
          }
      }

      val emittedFixedArgs = formalGroup.parameters.indices.toVector.flatMap { k =>
        alignment.winnerFixed(k) match {
          case Some(argIdx) =>
            Vector(argsChecked.attrArgs(argIdx))
          case None =>
            formalGroup.parameters(k).default match {
              case Some(defaultExpr) =>
                Vector(
                  Attributed[TypedPhase.Argument[Attributed]](
                    TypedPhase.Argument(defaultExpr, None),
                    defaultExpr.begin,
                    defaultExpr.end,
                    defaultExpr.properType
                  )
                )
              case None =>
                Vector.empty
            }
        }
      }

      val emittedVariadicPositionalArgs = alignment.variadicPositionalIndices.map(argsChecked.attrArgs)

      val emittedVariadicDefaultArgs =
        if (alignment.variadicPositionalIndices.isEmpty && argGroup.value.splat.isEmpty) {
          formalGroup.variadic.flatMap(_.default) match {
            case Some(defaultExpr) =>
              Vector(
                Attributed[TypedPhase.Argument[Attributed]](
                  TypedPhase.Argument(defaultExpr, None),
                  defaultExpr.begin,
                  defaultExpr.end,
                  defaultExpr.properType
                )
              )
            case None =>
              Vector.empty
          }
        } else {
          Vector.empty
        }

      val allEmittedArgs = emittedFixedArgs ++ emittedVariadicPositionalArgs ++ emittedVariadicDefaultArgs

      val attrGroup = Attributed[TypedPhase.ArgumentGroup[Attributed]](
        TypedPhase.ArgumentGroup(allEmittedArgs, attrSplatOpt),
        argGroup.begin,
        argGroup.end,
        CoreTypes.UnitT
      )

      GroupsAcc(gAcc.attrGroups :+ attrGroup, stAfterVariadicSubtypes)
    }

    if (numSuppliedGroups <= numFormalGroups) {
      val resultType = unwrapFunctionType(targetType, numSuppliedGroups)
      val attr = Attributed[TypedPhase.Expression[Attributed]](
        TypedPhase.Call.Standard(attrTarget, attrTypeArgs, checkedSigGroups.attrGroups),
        begin,
        end,
        resultType
      )
      (attr, checkedSigGroups.st)
    } else {
      val intermediateType = unwrapFunctionType(targetType, numFormalGroups)
      val excessGroups = args.drop(numFormalGroups)
      val (excessAttrGroups, finalType, sExcess) = checkSignaturelessGroups(intermediateType, excessGroups, scope, checkedSigGroups.st, targetName, begin, end, attrTarget.begin, attrTarget.end)
      val allAttrGroups = checkedSigGroups.attrGroups ++ excessAttrGroups
      val attr = Attributed[TypedPhase.Expression[Attributed]](
        TypedPhase.Call.Standard(attrTarget, attrTypeArgs, allAttrGroups),
        begin,
        end,
        finalType
      )
      (attr, sExcess)
    }
  }

  private def checkSingleSignaturelessGroup(group: Pos[LinkedPhase.ArgumentGroup[Pos]],
                                            paramTypes: Vector[ProperType[TypeId]],
                                            scope: UnifiedScope,
                                            state: TypeCheckerState,
                                            fnName: String,
                                            errBegin: CharIndex,
                                            errEnd: CharIndex): (Attributed[TypedPhase.ArgumentGroup[Attributed]], TypeCheckerState) = {
    val args = group.value.arguments
    val hasSplat = group.value.splat.isDefined
    val count = args.size

    final case class ArgsAcc(attrArgs: Vector[Attributed[TypedPhase.Argument[Attributed]]],
                             st: TypeCheckerState)
    val initArgsAcc = ArgsAcc(Vector.empty, state)

    val argsChecked = args.zipWithIndex.foldLeft(initArgsAcc) { case (aAcc, (arg, argIdx)) =>
      val expType = if (argIdx < paramTypes.size) Some(paramTypes(argIdx)) else None
      val (attrVal, nextSt) = checkArgumentWithExpected(arg.value.value, expType, scope, aAcc.st)
      val attrArg = attrArgument(attrVal, arg.value.name, arg.begin, arg.end)
      ArgsAcc(aAcc.attrArgs :+ attrArg, nextSt)
    }

    val (attrSplatOpt, splatElemTypeOpt, stAfterSplat) = group.value.splat match {
      case Some(splat) =>
        val (attrSplatArg, elemType, nextSt) = checkSplatArgument(splat, scope, argsChecked.st)
        (Some(attrSplatArg), elemType, nextSt)
      case None =>
        (None, None, argsChecked.st)
    }

    val sNamed = args.foldLeft(stAfterSplat) { (st, arg) =>
      arg.value.name match {
        case Some(nameIdent) =>
          val paramName = extractIdentName(nameIdent.value)
          st.addError(Pos(SemanticError.UnknownParameterName(paramName, fnName), nameIdent.begin, nameIdent.end))
        case None =>
          st
      }
    }

    val argTypes = argsChecked.attrArgs.map(_.properType) ++ splatElemTypeOpt.toVector

    val s3 = if (hasSplat) {
      sNamed.addError(Pos(SemanticError.NoSuchFunction(fnName, argTypes), errBegin, errEnd))
    } else if (count > paramTypes.size) {
      val firstExcess = args(paramTypes.size)
      sNamed.addError(Pos(SemanticError.TooManyArguments(fnName, paramTypes.size, count), firstExcess.begin, firstExcess.end))
    } else if (count < paramTypes.size) {
      sNamed.addError(Pos(SemanticError.NoSuchFunction(fnName, argTypes), errBegin, errEnd))
    } else {
      paramTypes.zip(argsChecked.attrArgs).foldLeft(sNamed) { case (accSt, (expected, attrArg)) =>
        val argExpr = attrArg.value.value
        val actual = argExpr.properType
        if (!typeUniverse.hierarchy.isSubtype(actual, expected)) {
          accSt.addError(Pos(SemanticError.TypeMismatch(expected, actual), argExpr.begin, argExpr.end))
        } else {
          accSt
        }
      }
    }

    val attrGroup = Attributed[TypedPhase.ArgumentGroup[Attributed]](
      TypedPhase.ArgumentGroup(argsChecked.attrArgs, attrSplatOpt),
      group.begin,
      group.end,
      CoreTypes.UnitT
    )
    (attrGroup, s3)
  }

  private def checkSignaturelessGroups(initialType: ProperType[TypeId],
                                       groups: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                       scope: UnifiedScope,
                                       state: TypeCheckerState,
                                       fnName: String,
                                       callBegin: CharIndex,
                                       callEnd: CharIndex,
                                       errBegin: CharIndex,
                                       errEnd: CharIndex): (Vector[Attributed[TypedPhase.ArgumentGroup[Attributed]]], ProperType[TypeId], TypeCheckerState) = {
    @tailrec
    def go(currType: ProperType[TypeId],
           remainingGroups: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
           accAttrGroups: Vector[Attributed[TypedPhase.ArgumentGroup[Attributed]]],
           st: TypeCheckerState): (Vector[Attributed[TypedPhase.ArgumentGroup[Attributed]]], ProperType[TypeId], TypeCheckerState) = {
      if (remainingGroups.isEmpty) {
        (accAttrGroups, currType, st)
      } else {
        val nextGroup = remainingGroups.head
        val restGroups = remainingGroups.tail

        currType match {
          case Type.Function(paramTypes, resultType) =>
            val (attrGroup, st1) = checkSingleSignaturelessGroup(nextGroup, paramTypes, scope, st, fnName, errBegin, errEnd)
            go(resultType, restGroups, accAttrGroups :+ attrGroup, st1)

          case nonCallable =>
            val (attrRemaining, _, s2) = checkArgumentGroups(remainingGroups, scope, st)
            val s3 = s2.addError(Pos(SemanticError.NotCallable(nonCallable), callBegin, callEnd))
            (accAttrGroups ++ attrRemaining, CoreTypes.NothingT, s3)
        }
      }
    }

    go(initialType, groups, Vector.empty, state)
  }

  private def checkSignaturelessFunctionCall(attrTarget: Attributed[TypedPhase.Expression[Attributed]],
                                             targetType: Type.Function[TypeId],
                                             args: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                             attrTypeArgs: Vector[Attributed[TypedPhase.TypeArgument[Attributed]]],
                                             begin: CharIndex,
                                             end: CharIndex,
                                             scope: UnifiedScope,
                                             state: TypeCheckerState,
                                             fnName: String): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = {
    val (attrGroups, finalType, sFinal) = checkSignaturelessGroups(targetType, args, scope, state, fnName, begin, end, attrTarget.begin, attrTarget.end)
    val attr = Attributed[TypedPhase.Expression[Attributed]](
      TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrGroups),
      begin,
      end,
      finalType
    )
    (attr, sFinal)
  }

  private def checkFunctionValueCall(attrTarget: Attributed[TypedPhase.Expression[Attributed]],
                                     targetType: ProperType[TypeId],
                                     typeArgs: Vector[Pos[LinkedPhase.TypeArgument[Pos]]],
                                     attrTypeArgs: Vector[Attributed[TypedPhase.TypeArgument[Attributed]]],
                                     args: Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]],
                                     begin: CharIndex,
                                     end: CharIndex,
                                     scope: UnifiedScope,
                                     state: TypeCheckerState,
                                     fnName: String,
                                     signatureOpt: Option[CallSignature],
                                     expectedType: Option[ProperType[TypeId]] = None): (Attributed[TypedPhase.Expression[Attributed]], TypeCheckerState) = errorFromExpression(attrTarget) match {
    case Some(err) =>
      val preserveTarget: (TypedInfo, ProperType[TypeId]) => Attributed[TypedPhase.Expression[Attributed]] = (_, _) => attrTarget
      buildFailedCallStandard(preserveTarget, attrTypeArgs, args, begin, end, err, scope, state)
    case None =>
      targetType match {
        case fnType@Type.Function(_, _) =>
          signatureOpt match {
            case Some(sig) =>
              checkSignatureCall(attrTarget, fnType, sig, args, attrTypeArgs, begin, end, scope, state, fnName, expectedType)
            case None =>
              checkSignaturelessFunctionCall(attrTarget, fnType, args, attrTypeArgs, begin, end, scope, state, fnName)
          }
        case nonCallable =>
          val queryGroups = args.map(g => SignatureQuery.Group(g.value.arguments.map(_ => SignatureQueryParameter.Unknown)))
          val query = if (queryGroups.isEmpty) SignatureQuery.empty else SignatureQuery.ofGroups(queryGroups: _*)
          val applyCandidates = methodResolver.getMethodCandidates(nonCallable, CommonMethodNames.apply, query).toVector
          if (applyCandidates.nonEmpty) {
            def buildApplyTarget(typedInfo: TypedInfo, tpe: ProperType[TypeId]): Attributed[TypedPhase.Expression[Attributed]] = {
              val attrName = attrIdent(typedInfo, attrTarget.begin, attrTarget.end, tpe)
              Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Select(attrTarget, attrName), attrTarget.begin, attrTarget.end, tpe)
            }

            checkStandardCandidates(
              applyCandidates,
              "apply",
              isMethod = true,
              receiverType = Some(nonCallable),
              buildApplyTarget,
              typeArgs,
              attrTypeArgs,
              args,
              begin,
              end,
              attrTarget.begin,
              attrTarget.end,
              scope,
              state,
              expectedType
            )
          } else {
            val (attrArgs, _, s2) = checkArgumentGroups(args, scope, state)
            val s3 = s2.addError(Pos(SemanticError.NotCallable(nonCallable), begin, end))
            val attr = Attributed[TypedPhase.Expression[Attributed]](TypedPhase.Call.Standard(attrTarget, attrTypeArgs, attrArgs), begin, end, CoreTypes.NothingT)
            (attr, s3)
          }
      }
  }
}

package software.kes.scaletta.internal.semantics

import software.kes.scaletta.api._
import software.kes.scaletta.common.Interpolator
import software.kes.scaletta.internal.Universe
import software.kes.scaletta.internal.ast._
import software.kes.scaletta.internal.builtins.MethodResolver
import software.kes.scaletta.internal.interpolators.{CustomInterpolatorLookup, InterpolatorNameLookup, LinkedInterpolator}
import software.kes.scaletta.internal.reporting.{CharIndex, Pos}
import software.kes.scaletta.internal.runtime.CoreTypes
import software.kes.scaletta.internal.semantics.Linker.{Input, Output}
import software.kes.scaletta.internal.semantics.SemanticHelpers._
import software.kes.scaletta.internal.symbols.{SignatureQuery, SignatureQueryParameter}
import software.kes.scaletta.internal.types.{ConjunctionType, TypeNameIndex, TypeResolutionError}

object Linker {
  type Input = DesugaredPhase.Expression[Pos]
  type Output = LinkedPhase.Expression[Pos]

  def create(universe: Universe,
             importScope: ImportScope): Linker =
    new Linker(universe, universe.typeUniverse.nameIndex, universe, universe, importScope)

  def create(universe: Universe): Linker =
    new Linker(universe, universe.typeUniverse.nameIndex, universe, universe, ImportScope.default)
}

/**
 * Traverses the AST in a single linear pass to resolve type annotations, lexical scoping,
 * and coordinate variable slot assignments. Enforces strict forward-reference checks within blocks,
 * binds local variables to (depth, slot) coordinates, detects semantic scoping and type resolution errors,
 * and enriches call sites with candidate overload collections.
 */
final class Linker private(methodResolver: MethodResolver,
                           typeNameIndex: TypeNameIndex,
                           customInterpolatorLookup: CustomInterpolatorLookup,
                           interpolatorNameLookup: InterpolatorNameLookup,
                           importScope: ImportScope) {

  def link(input: Input): Output = linkExpression(input, UnifiedScope.empty)

  private[semantics] def linkPosExpression(posExpr: Pos[DesugaredPhase.Expression[Pos]],
                                           scope: UnifiedScope): Pos[LinkedPhase.Expression[Pos]] =
    Pos(linkExpression(posExpr.value, scope), posExpr.begin, posExpr.end)

  private[semantics] def linkExpression(expr: DesugaredPhase.Expression[Pos],
                                        scope: UnifiedScope): LinkedPhase.Expression[Pos] = {
    expr match {
      case DesugaredPhase.Expression.Error(err) =>
        LinkedPhase.Expression.Error(err)

      case lit: DesugaredPhase.Literal[Pos] @unchecked =>
        linkLiteral(lit)

      case DesugaredPhase.Reference(id) =>
        LinkedPhase.Reference(linkIdentifier(id, scope))

      case DesugaredPhase.Select(qualifier, name) =>
        val qualifiedPathOpt = extractQualifiedName(DesugaredPhase.Select(qualifier, name), scope)
        val staticCandidatesOpt = qualifiedPathOpt.flatMap { segments =>
          val fullPathStr = segments.mkString(".")
          val tryParsed = QualifiedName.tryParsePartial(fullPathStr).fold(
            _ => QualifiedName.tryParseFull(fullPathStr).toOption,
            p => Some(p)
          )
          tryParsed.flatMap { qName =>
            val candidates = methodResolver.getStaticFunctionCandidates(qName, importScope, SignatureQuery.empty)
            if (candidates.nonEmpty) Some(candidates.toVector) else None
          }
        }
        staticCandidatesOpt match {
          case Some(candidates) =>
            val ident = posIdent(LinkedInfo.StaticFunctionCandidates(name.value.name, Vector.empty, candidates), name.begin, name.end)
            LinkedPhase.Select(linkPosExpression(qualifier, scope), ident)
          case None =>
            LinkedPhase.Select(linkPosExpression(qualifier, scope), linkFieldSite(name))
        }

      case DesugaredPhase.Typed(expression, ascription) =>
        LinkedPhase.Typed(linkPosExpression(expression, scope), ascribeTypeIdent(ascription, scope))

      case DesugaredPhase.Tuple(elements) =>
        LinkedPhase.Tuple(
          elements.foldLeft(Vector.empty[Pos[LinkedPhase.Expression[Pos]]]) { (acc, el) =>
            acc :+ linkPosExpression(el, scope)
          }
        )

      case DesugaredPhase.Conditional(condition, thenBranch, elseBranch) =>
        LinkedPhase.Conditional(
          linkPosExpression(condition, scope),
          linkPosExpression(thenBranch, scope),
          linkPosExpression(elseBranch, scope)
        )

      case DesugaredPhase.Call.Infix(left, operation, typeArgs, right) =>
        val isRightAssoc = operation.value.name.endsWith(":")
        val receiverExpr = if (isRightAssoc) right else left
        val argExpr = if (isRightAssoc) left else right
        val receiverTypeOpt = resolveReceiverType(receiverExpr.value, scope)
        val argParam = extractAscribedType(argExpr.value, scope) match {
          case Some(t) => SignatureQueryParameter.OfType(t)
          case None => SignatureQueryParameter.Unknown
        }
        val query = SignatureQuery.of(argParam)
        val opName = operation.value.name
        val linkedOpInfo = if (scope.isDisallowedSelfRef(opName)) {
          LinkedInfo.Error(SemanticError.RecursiveReference(opName))
        } else {
          val candidates = receiverTypeOpt match {
            case Some(recType) =>
              methodResolver.getMethodCandidates(recType, Name(opName), query)
            case None =>
              methodResolver.getMethodCandidates(Name(opName), query)
          }
          if (candidates.nonEmpty) {
            LinkedInfo.MethodCandidates(opName, Vector(1), candidates.toVector)
          } else {
            val ascribedArgs = extractAscribedType(argExpr.value, scope).fold(Vector.empty[ProperType[TypeId]])(t => Vector(t))
            val err = receiverTypeOpt match {
              case Some(recType) => SemanticError.NoSuchMethod(recType, opName, ascribedArgs)
              case None => SemanticError.NoSuchFunction(opName, ascribedArgs)
            }
            LinkedInfo.Error(err)
          }
        }
        val linkedOp = posIdent(linkedOpInfo, operation.begin, operation.end)
        LinkedPhase.Call.Infix(
          linkPosExpression(left, scope),
          linkedOp,
          linkTypeArgs(typeArgs, scope),
          linkPosExpression(right, scope)
        )

      case DesugaredPhase.Call.Standard(target, typeArgs, args) =>
        val (argArities, query, ascribedArgs) = buildSignatureQueryForArgs(args, scope)
        val linkedTypeArgs = linkTypeArgs(typeArgs, scope)
        val linkedArgs = linkArgumentGroups(args, scope)
        val linkedTarget = linkCallTarget(target, argArities, query, ascribedArgs, scope)
        LinkedPhase.Call.Standard(
          linkedTarget,
          linkedTypeArgs,
          linkedArgs
        )

      case DesugaredPhase.Lambda(params, body) =>
        linkLambda(params, body, scope)

      case DesugaredPhase.InterpolatedString(interpolator, initial, segments) =>
        val linkedInterpolator: LinkedInterpolator = interpolator match {
          case Interpolator.S => LinkedInterpolator.S
          case Interpolator.Raw => LinkedInterpolator.Raw
          case Interpolator.F => LinkedInterpolator.F
          case Interpolator.Custom(name) =>
            interpolatorNameLookup.getInterpolatorByName(Name(name)) match {
              case Some(id) =>
                val custom = customInterpolatorLookup.getCustomInterpolator(id)
                LinkedInterpolator.Custom(id, custom.returnType)
              case None =>
                LinkedInterpolator.Error(SemanticError.NoSuchInterpolator(name))
            }
        }
        val newSegments = segments.foldLeft(Vector.empty[LinkedPhase.InterpolatorSegment[Pos]]) {
          case (acc, seg) =>
            acc :+ LinkedPhase.InterpolatorSegment(linkPosExpression(seg.expression, scope),
              seg.trailing, seg.format)
        }
        LinkedPhase.InterpolatedString(linkedInterpolator, initial, newSegments)

      case DesugaredPhase.Match(expression, cases) =>
        LinkedPhase.Match(linkPosExpression(expression, scope), linkCases(cases, scope))

      case DesugaredPhase.Block(declarations, result) =>
        linkBlock(declarations, result, scope)
    }
  }

  private def linkCallTarget(target: Pos[DesugaredPhase.Expression[Pos]],
                             argArities: Vector[Int],
                             query: SignatureQuery,
                             ascribedArgs: Vector[ProperType[TypeId]],
                             scope: UnifiedScope): Pos[LinkedPhase.Expression[Pos]] = {
    target.value match {
      case DesugaredPhase.Reference(id) =>
        val name = id.value.name
        val linkedInfo = if (scope.isDisallowedSelfRef(name)) {
          LinkedInfo.Error(SemanticError.RecursiveReference(name))
        } else if (scope.isFutureInBlock(name)) {
          LinkedInfo.Error(SemanticError.ForwardReference(name))
        } else {
          scope.lookup(name) match {
            case Some((depth, binding)) =>
              LinkedInfo.Local(depth, binding.slot, name, binding.kind)
            case None =>
              val qName = QualifiedName.tryParsePartial(name).fold(_ => QualifiedName.local(Name(name)), identity)
              val candidates = methodResolver.getStaticFunctionCandidates(qName, importScope, query)
              if (candidates.nonEmpty) {
                LinkedInfo.StaticFunctionCandidates(name, argArities, candidates.toVector)
              } else {
                val zeroArityCandidates = methodResolver.getStaticFunctionCandidates(qName, importScope, SignatureQuery.empty)
                if (zeroArityCandidates.nonEmpty) {
                  LinkedInfo.StaticFunctionCandidates(name, Vector.empty, zeroArityCandidates.toVector)
                } else {
                  LinkedInfo.Error(SemanticError.NoSuchFunction(name, ascribedArgs))
                }
              }
          }
        }
        Pos(LinkedPhase.Reference(posIdent(linkedInfo, id.begin, id.end)), target.begin, target.end)

      case DesugaredPhase.Select(qualifier, nameIdent) =>
        val nameStr = nameIdent.value.name
        val qualifiedPathOpt = extractQualifiedName(qualifier.value, scope)
        val linkedInfo = qualifiedPathOpt match {
          case Some(segments) =>
            val fullPathStr = (segments :+ nameStr).mkString(".")
            val tryParsed = QualifiedName.tryParsePartial(fullPathStr).fold(
              _ => QualifiedName.tryParseFull(fullPathStr).toOption,
              p => Some(p)
            )
            tryParsed match {
              case Some(qName) =>
                val staticCandidates = methodResolver.getStaticFunctionCandidates(qName, importScope, query)
                if (staticCandidates.nonEmpty) {
                  LinkedInfo.StaticFunctionCandidates(nameStr, argArities, staticCandidates.toVector)
                } else {
                  resolveMethodOnSelect(qualifier.value, nameStr, argArities, query, ascribedArgs, scope)
                }
              case None =>
                resolveMethodOnSelect(qualifier.value, nameStr, argArities, query, ascribedArgs, scope)
            }
          case None =>
            resolveMethodOnSelect(qualifier.value, nameStr, argArities, query, ascribedArgs, scope)
        }
        Pos(
          LinkedPhase.Select(
            linkPosExpression(qualifier, scope),
            posIdent(linkedInfo, nameIdent.begin, nameIdent.end)
          ),
          target.begin,
          target.end
        )

      case _ =>
        linkPosExpression(target, scope)
    }
  }

  private def resolveMethodOnSelect(qualifier: DesugaredPhase.Expression[Pos],
                                    nameStr: String,
                                    argArities: Vector[Int],
                                    query: SignatureQuery,
                                    ascribedArgs: Vector[ProperType[TypeId]],
                                    scope: UnifiedScope): LinkedInfo = {
    val receiverTypeOpt = resolveReceiverType(qualifier, scope)
    val candidates = receiverTypeOpt match {
      case Some(recType) =>
        methodResolver.getMethodCandidates(recType, Name(nameStr), query)
      case None =>
        methodResolver.getMethodCandidates(Name(nameStr), query)
    }
    if (candidates.nonEmpty) {
      LinkedInfo.MethodCandidates(nameStr, argArities, candidates.toVector)
    } else {
      val err = receiverTypeOpt match {
        case Some(recType) => SemanticError.NoSuchMethod(recType, nameStr, ascribedArgs)
        case None => SemanticError.NoSuchFunction(nameStr, ascribedArgs)
      }
      LinkedInfo.Error(err)
    }
  }

  private def extractQualifiedName(expr: DesugaredPhase.Expression[Pos],
                                   scope: UnifiedScope): Option[Vector[String]] = {
    expr match {
      case DesugaredPhase.Reference(id) if scope.lookup(id.value.name).isEmpty =>
        Some(Vector(id.value.name))
      case DesugaredPhase.Select(q, n) =>
        extractQualifiedName(q.value, scope) match {
          case Some(segments) => Some(segments :+ n.value.name)
          case None => None
        }
      case _ =>
        None
    }
  }

  private def buildSignatureQueryForArgs(groups: Vector[Pos[DesugaredPhase.ArgumentGroup[Pos]]],
                                         scope: UnifiedScope): (Vector[Int], SignatureQuery, Vector[ProperType[TypeId]]) = {
    case class Acc(arities: Vector[Int],
                   queryGroups: Vector[SignatureQuery.Group],
                   ascribedTypes: Vector[ProperType[TypeId]])

    val initial = Acc(Vector.empty, Vector.empty, Vector.empty)
    val res = groups.foldLeft(initial) { (acc, group) =>
      case class GroupAcc(params: Vector[SignatureQueryParameter],
                          ascribed: Vector[ProperType[TypeId]])
      val gInitial = GroupAcc(Vector.empty, Vector.empty)
      val gRes = group.value.arguments.foldLeft(gInitial) { (gAcc, arg) =>
        extractAscribedType(arg.value.value.value, scope) match {
          case Some(t) =>
            GroupAcc(gAcc.params :+ SignatureQueryParameter.OfType(t), gAcc.ascribed :+ t)
          case None =>
            GroupAcc(gAcc.params :+ SignatureQueryParameter.Unknown, gAcc.ascribed)
        }
      }
      Acc(
        acc.arities :+ group.value.arguments.size,
        acc.queryGroups :+ SignatureQuery.Group(gRes.params),
        acc.ascribedTypes ++ gRes.ascribed
      )
    }
    (res.arities, SignatureQuery.ofGroups(res.queryGroups: _*), res.ascribedTypes)
  }

  private def extractAscribedType(expr: DesugaredPhase.Expression[Pos],
                                  scope: UnifiedScope): Option[ProperType[TypeId]] =
    expr match {
      case DesugaredPhase.Typed(_, ascription) =>
        resolveTypeIdentifier(ascription.value, scope) match {
          case Right(tpe) => Some(tpe)
          case Left(_) => None
        }
      case _ =>
        None
    }

  private def literalType(lit: DesugaredPhase.Literal[Pos]): ProperType[TypeId] = lit match {
    case DesugaredPhase.Literal.IntLiteral(_) => CoreTypes.IntT
    case DesugaredPhase.Literal.LongLiteral(_) => CoreTypes.LongT
    case DesugaredPhase.Literal.FloatLiteral(_) => CoreTypes.FloatT
    case DesugaredPhase.Literal.DoubleLiteral(_) => CoreTypes.DoubleT
    case DesugaredPhase.Literal.True() => CoreTypes.BooleanT
    case DesugaredPhase.Literal.False() => CoreTypes.BooleanT
    case DesugaredPhase.Literal.Null() => CoreTypes.NullT
    case DesugaredPhase.Literal.CharLiteral(_) => CoreTypes.CharT
    case DesugaredPhase.Literal.StringLiteral(_) => CoreTypes.StringT
    case DesugaredPhase.Literal.UnitLiteral() => CoreTypes.UnitT
  }

  private def resolveReceiverType(expr: DesugaredPhase.Expression[Pos],
                                  scope: UnifiedScope): Option[ProperType[TypeId]] =
    expr match {
      case DesugaredPhase.Typed(_, ascription) =>
        resolveTypeIdentifier(ascription.value, scope) match {
          case Right(tpe) => Some(tpe)
          case Left(_) => None
        }
      case lit: DesugaredPhase.Literal[Pos] @unchecked =>
        Some(literalType(lit))
      case DesugaredPhase.Reference(id) =>
        scope.lookup(id.value.name).flatMap { case (_, binding) =>
          binding.tpe
        }.orElse {
          val qName = QualifiedName.tryParsePartial(id.value.name).fold(_ => QualifiedName.local(Name(id.value.name)), identity)
          val candidates = methodResolver.getStaticFunctionCandidates(qName, importScope, SignatureQuery.empty)
          candidates.headOption.map(_.returnType.asInstanceOf[ProperType[TypeId]])
        }
      case s@DesugaredPhase.Select(_, _) =>
        extractQualifiedName(s, scope).flatMap { segments =>
          val fullPathStr = segments.mkString(".")
          val tryParsed = QualifiedName.tryParsePartial(fullPathStr).fold(
            _ => QualifiedName.tryParseFull(fullPathStr).toOption,
            p => Some(p)
          )
          tryParsed.flatMap { qName =>
            val candidates = methodResolver.getStaticFunctionCandidates(qName, importScope, SignatureQuery.empty)
            candidates.headOption.map(_.returnType.asInstanceOf[ProperType[TypeId]])
          }
        }
      case _ =>
        None
    }

  private def linkIdentifier(id: Pos[Identifier],
                             scope: UnifiedScope): Pos[LinkedPhase.Ident] = {
    val name = id.value.name
    val info = if (scope.isDisallowedSelfRef(name)) {
      LinkedInfo.Error(SemanticError.RecursiveReference(name))
    } else if (scope.isFutureInBlock(name)) {
      LinkedInfo.Error(SemanticError.ForwardReference(name))
    } else {
      scope.lookup(name) match {
        case Some((depth, binding)) =>
          LinkedInfo.Local(depth, binding.slot, name, binding.kind)
        case None =>
          val qName = QualifiedName.tryParsePartial(name).fold(_ => QualifiedName.local(Name(name)), identity)
          val candidates = methodResolver.getStaticFunctionCandidates(qName, importScope, SignatureQuery.empty)
          if (candidates.nonEmpty) {
            LinkedInfo.StaticFunctionCandidates(name, Vector.empty, candidates.toVector)
          } else {
            LinkedInfo.Error(SemanticError.UnknownIdentifier(name))
          }
      }
    }
    posIdent(info, id.begin, id.end)
  }

  private def linkFieldSite(name: Pos[Identifier]): Pos[LinkedPhase.Ident] = {
    val info = LinkedInfo.FieldSite(name.value.name)
    posIdent(info, name.begin, name.end)
  }

  private def linkLiteral(lit: DesugaredPhase.Literal[Pos]): LinkedPhase.Literal[Pos] = {
    lit match {
      case DesugaredPhase.Literal.IntLiteral(v) => LinkedPhase.Literal.IntLiteral(v)
      case DesugaredPhase.Literal.LongLiteral(v) => LinkedPhase.Literal.LongLiteral(v)
      case DesugaredPhase.Literal.FloatLiteral(v) => LinkedPhase.Literal.FloatLiteral(v)
      case DesugaredPhase.Literal.DoubleLiteral(v) => LinkedPhase.Literal.DoubleLiteral(v)
      case DesugaredPhase.Literal.True() => LinkedPhase.Literal.True()
      case DesugaredPhase.Literal.False() => LinkedPhase.Literal.False()
      case DesugaredPhase.Literal.Null() => LinkedPhase.Literal.Null()
      case DesugaredPhase.Literal.CharLiteral(v) => LinkedPhase.Literal.CharLiteral(v)
      case DesugaredPhase.Literal.StringLiteral(v) => LinkedPhase.Literal.StringLiteral(v)
      case DesugaredPhase.Literal.UnitLiteral() => LinkedPhase.Literal.UnitLiteral()
    }
  }

  private def linkTypeArgs(typeArgs: Vector[Pos[DesugaredPhase.TypeArgument[Pos]]],
                           scope: UnifiedScope): Vector[Pos[LinkedPhase.TypeArgument[Pos]]] =
    typeArgs.foldLeft(Vector.empty[Pos[LinkedPhase.TypeArgument[Pos]]]) { (acc, ta) =>
      acc :+ Pos(LinkedPhase.TypeArgument[Pos](ascribeTypeIdent(ta.value.typ, scope)), ta.begin, ta.end)
    }

  private def linkArgumentGroups(groups: Vector[Pos[DesugaredPhase.ArgumentGroup[Pos]]],
                                 scope: UnifiedScope): Vector[Pos[LinkedPhase.ArgumentGroup[Pos]]] = {
    groups.foldLeft(Vector.empty[Pos[LinkedPhase.ArgumentGroup[Pos]]]) { (acc, ag) =>
      val newArgs = ag.value.arguments.foldLeft(Vector.empty[Pos[LinkedPhase.Argument[Pos]]]) { (aAcc, arg) =>
        val linkedValue = linkPosExpression(arg.value.value, scope)
        val linkedName = arg.value.name.fold[Option[Pos[LinkedPhase.Ident]]](None) { n =>
          Some(linkIdentifier(n, scope))
        }
        aAcc :+ Pos(LinkedPhase.Argument(linkedValue, linkedName), arg.begin, arg.end)
      }
      val newSplat = ag.value.splat.fold[Option[Pos[LinkedPhase.Argument[Pos]]]](None) { s =>
        val linkedValue = linkPosExpression(s.value.value, scope)
        val linkedName = s.value.name.fold[Option[Pos[LinkedPhase.Ident]]](None) { n =>
          Some(linkIdentifier(n, scope))
        }
        Some(Pos(LinkedPhase.Argument(linkedValue, linkedName), s.begin, s.end))
      }
      acc :+ Pos(LinkedPhase.ArgumentGroup(newArgs, newSplat), ag.begin, ag.end)
    }
  }

  private def linkLambda(params: Vector[Pos[DesugaredPhase.LambdaParameter[Pos]]],
                         body: Pos[DesugaredPhase.Expression[Pos]],
                         scope: UnifiedScope): LinkedPhase.Lambda[Pos] = {
    case class Acc(seen: Set[String],
                   bindings: Vector[UnifiedScopeBinding],
                   linkedParams: Vector[Pos[LinkedPhase.LambdaParameter[Pos]]])

    val initial = Acc(Set.empty, Vector.empty, Vector.empty)
    val result = params.zipWithIndex.foldLeft(initial) { case (acc, (p, idx)) =>
      val paramName = p.value.name.value.name
      val linkedTyp = p.value.typ.fold[Option[Pos[LinkedPhase.TypeIdent[Pos]]]](None) { t =>
        Some(ascribeTypeIdent(t, scope))
      }
      if (acc.seen.contains(paramName)) {
        val linkedIdent = posIdent(LinkedInfo.Error(SemanticError.DuplicateDefinition(paramName)), p.value.name.begin, p.value.name.end)
        val linkedParam = Pos(LinkedPhase.LambdaParameter(linkedIdent, linkedTyp), p.begin, p.end)
        acc.copy(linkedParams = acc.linkedParams :+ linkedParam)
      } else {
        val binding = UnifiedScopeBinding(paramName, idx, LocalBindingKind.Parameter, None)
        val linkedIdent = posIdent(LinkedInfo.Local(0, idx, paramName, LocalBindingKind.Parameter), p.value.name.begin, p.value.name.end)
        val linkedParam = Pos(LinkedPhase.LambdaParameter(linkedIdent, linkedTyp), p.begin, p.end)
        Acc(acc.seen + paramName, acc.bindings :+ binding, acc.linkedParams :+ linkedParam)
      }
    }

    val paramNames = result.bindings.foldLeft(Set.empty[String]) { (acc, b) =>
      acc + b.name
    }
    val lambdaScope = pushBindingFrame(
      scope,
      result.bindings,
      currentFuture(scope) -- paramNames,
      currentDisallowed(scope) -- paramNames
    )
    val linkedBody = linkPosExpression(body, lambdaScope)
    LinkedPhase.Lambda(result.linkedParams, linkedBody)
  }

  private def linkCases(cases: Vector[Pos[DesugaredPhase.Case[Pos]]],
                        scope: UnifiedScope): Vector[Pos[LinkedPhase.Case[Pos]]] = {
    cases.foldLeft(Vector.empty[Pos[LinkedPhase.Case[Pos]]]) { (acc, c) =>
      acc :+ linkCase(c, scope)
    }
  }

  private def linkCase(c: Pos[DesugaredPhase.Case[Pos]],
                       scope: UnifiedScope): Pos[LinkedPhase.Case[Pos]] = {
    val varNames = extractPatternVarNames(c.value.pattern)

    val (bindings, bindingMap) = varNames.foldLeft((Vector.empty[UnifiedScopeBinding], Map.empty[String, UnifiedScopeBinding])) {
      case ((bList, bMap), name) =>
        if (bMap.contains(name)) {
          (bList, bMap)
        } else {
          val slot = bList.length
          val binding = UnifiedScopeBinding(name, slot, LocalBindingKind.PatternBinding, None)
          (bList :+ binding, bMap + (name -> binding))
        }
    }

    val caseNames = bindings.foldLeft(Set.empty[String]) { (acc, b) =>
      acc + b.name
    }
    val caseScope = pushBindingFrame(
      scope,
      bindings,
      currentFuture(scope) -- caseNames,
      currentDisallowed(scope) -- caseNames
    )
    val linkedPattern = linkPattern(c.value.pattern, 0, bindingMap, scope)
    val linkedGuard = c.value.guard.fold[Option[Pos[LinkedPhase.Expression[Pos]]]](None) { g =>
      Some(linkPosExpression(g, caseScope))
    }
    val linkedBody = linkPosExpression(c.value.body, caseScope)
    Pos(LinkedPhase.Case(linkedPattern, linkedGuard, linkedBody), c.begin, c.end)
  }

  private def linkBlock(declarations: Vector[Pos[DesugaredPhase.Declaration[Pos]]],
                        result: Pos[DesugaredPhase.Expression[Pos]],
                        scope: UnifiedScope): LinkedPhase.Block[Pos] = {
    val allFutureNames: Set[String] = declarations.foldLeft(Set.empty[String]) { (acc, d) =>
      acc ++ declaredNamesIn(d)
    }

    val blockScope = pushBindingFrame(
      scope,
      Vector.empty,
      currentFuture(scope) ++ allFutureNames,
      currentDisallowed(scope)
    )

    case class BlockAcc(currentScope: UnifiedScope,
                        linkedDecls: Vector[Pos[LinkedPhase.Declaration[Pos]]])

    val initialAcc = BlockAcc(blockScope, Vector.empty)
    val blockResult = declarations.foldLeft(initialAcc) { (acc, decl) =>
      val declNames = declaredNamesIn(decl)

      decl.value match {
        case DesugaredPhase.Declaration.Val(pattern, rhs) =>
          val varNames = extractPatternVarNames(pattern)
          val selfDisallowedScope = acc.currentScope.modifyCurrentFrame(f =>
            f.copy(
              futureInBlock = f.futureInBlock -- varNames,
              disallowedSelfRefs = f.disallowedSelfRefs ++ varNames
            )
          )
          val linkedRhs = linkPosExpression(rhs, selfDisallowedScope)
          val (newBindings, bindingMap) = varNames.foldLeft((Vector.empty[UnifiedScopeBinding], Map.empty[String, UnifiedScopeBinding])) {
            case ((bList, bMap), name) =>
              val isDuplicate = acc.currentScope.lookup(name).exists(_._1 == 0) || bMap.contains(name)
              if (isDuplicate) {
                (bList, bMap)
              } else {
                val slot = acc.currentScope.frames.headOption.fold(0)(_.slotCount) + bList.length
                val binding = UnifiedScopeBinding(name, slot, LocalBindingKind.Val, None)
                (bList :+ binding, bMap + (name -> binding))
              }
          }
          val linkedPattern = linkPattern(pattern, 0, bindingMap, selfDisallowedScope)
          val nextScope = acc.currentScope.modifyCurrentFrame { f =>
            val updated = f.addBindings(newBindings)
            updated.copy(futureInBlock = updated.futureInBlock -- declNames)
          }
          val newDecl: LinkedPhase.Declaration[Pos] = LinkedPhase.Declaration.Val(linkedPattern, linkedRhs)
          BlockAcc(nextScope, acc.linkedDecls :+ Pos(newDecl, decl.begin, decl.end))

        case DesugaredPhase.Declaration.LazyVal(pattern, rhs) =>
          val varNames = extractPatternVarNames(pattern)
          val selfDisallowedScope = acc.currentScope.modifyCurrentFrame(f =>
            f.copy(
              futureInBlock = f.futureInBlock -- varNames,
              disallowedSelfRefs = f.disallowedSelfRefs ++ varNames
            )
          )
          val linkedRhs = linkPosExpression(rhs, selfDisallowedScope)
          val (newBindings, bindingMap) = varNames.foldLeft((Vector.empty[UnifiedScopeBinding], Map.empty[String, UnifiedScopeBinding])) {
            case ((bList, bMap), name) =>
              val isDuplicate = acc.currentScope.lookup(name).exists(_._1 == 0) || bMap.contains(name)
              if (isDuplicate) {
                (bList, bMap)
              } else {
                val slot = acc.currentScope.frames.headOption.fold(0)(_.slotCount) + bList.length
                val binding = UnifiedScopeBinding(name, slot, LocalBindingKind.LazyVal, None)
                (bList :+ binding, bMap + (name -> binding))
              }
          }
          val linkedPattern = linkPattern(pattern, 0, bindingMap, selfDisallowedScope)
          val nextScope = acc.currentScope.modifyCurrentFrame { f =>
            val updated = f.addBindings(newBindings)
            updated.copy(futureInBlock = updated.futureInBlock -- declNames)
          }
          val newDecl: LinkedPhase.Declaration[Pos] = LinkedPhase.Declaration.LazyVal(linkedPattern, linkedRhs)
          BlockAcc(nextScope, acc.linkedDecls :+ Pos(newDecl, decl.begin, decl.end))

        case DesugaredPhase.Declaration.Def(name, paramGroups, returnType, body) =>
          val defName = name.value.name
          val isDuplicate = acc.currentScope.lookup(defName).exists(_._1 == 0)
          val defSlot = acc.currentScope.frames.headOption.fold(0)(_.slotCount)
          val defBinding = UnifiedScopeBinding(defName, defSlot, LocalBindingKind.Def, None)
          val linkedName = if (isDuplicate) {
            posIdent(LinkedInfo.Error(SemanticError.DuplicateDefinition(defName)), name.begin, name.end)
          } else {
            posIdent(LinkedInfo.Local(0, defSlot, defName, LocalBindingKind.Def), name.begin, name.end)
          }

          val selfDisallowedScope = acc.currentScope.modifyCurrentFrame(f =>
            f.copy(
              futureInBlock = f.futureInBlock - defName,
              disallowedSelfRefs = f.disallowedSelfRefs + defName
            )
          )
          val (paramBindings, linkedParamGroups) = linkFormalParamGroups(paramGroups, selfDisallowedScope)
          val paramNames = paramBindings.foldLeft(Set.empty[String]) { (s, b) =>
            s + b.name
          }
          val defBodyScope = pushBindingFrame(
            selfDisallowedScope,
            paramBindings,
            currentFuture(selfDisallowedScope),
            currentDisallowed(selfDisallowedScope) -- paramNames
          )
          val linkedBody = linkPosExpression(body, defBodyScope)
          val linkedReturnType = returnType.fold[Option[Pos[LinkedPhase.TypeIdent[Pos]]]](None) { rt =>
            Some(ascribeTypeIdent(rt, selfDisallowedScope))
          }

          val newDecl: LinkedPhase.Declaration[Pos] = LinkedPhase.Declaration.Def(linkedName, linkedParamGroups, linkedReturnType, linkedBody)
          val nextScope = acc.currentScope.modifyCurrentFrame { f =>
            val withFuture = f.copy(futureInBlock = f.futureInBlock -- declNames)
            if (isDuplicate) {
              withFuture
            } else {
              withFuture.addBinding(defBinding)
            }
          }
          BlockAcc(nextScope, acc.linkedDecls :+ Pos(newDecl, decl.begin, decl.end))

        case DesugaredPhase.Declaration.Error(err) =>
          val newDecl: LinkedPhase.Declaration[Pos] = LinkedPhase.Declaration.Error(err)
          val nextScope = acc.currentScope.modifyCurrentFrame { f =>
            f.copy(futureInBlock = f.futureInBlock -- declNames)
          }
          BlockAcc(nextScope, acc.linkedDecls :+ Pos(newDecl, decl.begin, decl.end))

        case DesugaredPhase.Declaration.UnboundExpression(expr) =>
          val linkedExpr = linkPosExpression(expr, acc.currentScope)
          val newDecl: LinkedPhase.Declaration[Pos] = LinkedPhase.Declaration.UnboundExpression(linkedExpr)
          val nextScope = acc.currentScope.modifyCurrentFrame { f =>
            f.copy(futureInBlock = f.futureInBlock -- declNames)
          }
          BlockAcc(nextScope, acc.linkedDecls :+ Pos(newDecl, decl.begin, decl.end))
      }
    }

    val linkedResult = linkPosExpression(result, blockResult.currentScope)
    LinkedPhase.Block(blockResult.linkedDecls, linkedResult)
  }

  private[semantics] def linkPattern(pattern: Pos[DesugaredPhase.Pattern[Pos]],
                                     depth: Int,
                                     scopeBindings: Map[String, UnifiedScopeBinding],
                                     scope: UnifiedScope): Pos[LinkedPhase.Pattern[Pos]] =
    linkPatternWithSeen(pattern, depth, scopeBindings, scope, Set.empty)._1

  private def linkPatternWithSeen(pattern: Pos[DesugaredPhase.Pattern[Pos]],
                                  depth: Int,
                                  scopeBindings: Map[String, UnifiedScopeBinding],
                                  scope: UnifiedScope,
                                  seen: Set[String]): (Pos[LinkedPhase.Pattern[Pos]], Set[String]) = {
    pattern.value match {
      case DesugaredPhase.Pattern.Identifier(name) =>
        val n = name.value.name
        val (info, nextSeen) = if (seen.contains(n)) {
          (LinkedInfo.Error(SemanticError.DuplicateDefinition(n)), seen)
        } else {
          val resolved = scopeBindings.get(n).fold[LinkedInfo](LinkedInfo.Error(SemanticError.DuplicateDefinition(n))) { sb =>
            LinkedInfo.Local(depth, sb.slot, n, sb.kind)
          }
          (resolved, seen + n)
        }
        (Pos(LinkedPhase.Pattern.Identifier(posIdent(info, name.begin, name.end)), pattern.begin, pattern.end), nextSeen)

      case DesugaredPhase.Pattern.Wildcard() =>
        (Pos(LinkedPhase.Pattern.Wildcard(), pattern.begin, pattern.end), seen)

      case DesugaredPhase.Pattern.Literal(value) =>
        (Pos(LinkedPhase.Pattern.Literal(Pos(linkLiteral(value.value), value.begin, value.end)), pattern.begin, pattern.end), seen)

      case DesugaredPhase.Pattern.As(name, inner) =>
        val n = name.value.name
        val (info, seenAfterName) = if (seen.contains(n)) {
          (LinkedInfo.Error(SemanticError.DuplicateDefinition(n)), seen)
        } else {
          val resolved = scopeBindings.get(n).fold[LinkedInfo](LinkedInfo.Error(SemanticError.DuplicateDefinition(n))) { sb =>
            LinkedInfo.Local(depth, sb.slot, n, sb.kind)
          }
          (resolved, seen + n)
        }
        val linkedIdent = posIdent(info, name.begin, name.end)
        val (linkedInner, finalSeen) = linkPatternWithSeen(inner, depth, scopeBindings, scope, seenAfterName)
        (Pos(LinkedPhase.Pattern.As(linkedIdent, linkedInner), pattern.begin, pattern.end), finalSeen)

      case DesugaredPhase.Pattern.Typed(inner, ascription) =>
        val (linkedInner, finalSeen) = linkPatternWithSeen(inner, depth, scopeBindings, scope, seen)
        (Pos(LinkedPhase.Pattern.Typed(linkedInner, ascribeTypeIdent(ascription, scope)), pattern.begin, pattern.end), finalSeen)

      case DesugaredPhase.Pattern.Tuple(elements) =>
        val (linkedElements, finalSeen) = elements.foldLeft((Vector.empty[Pos[LinkedPhase.Pattern[Pos]]], seen)) { case ((acc, s), el) =>
          val (linkedEl, nextS) = linkPatternWithSeen(el, depth, scopeBindings, scope, s)
          (acc :+ linkedEl, nextS)
        }
        (Pos(LinkedPhase.Pattern.Tuple(linkedElements), pattern.begin, pattern.end), finalSeen)

      case DesugaredPhase.Pattern.Product(typeId, args) =>
        val (linkedArgs, finalSeen) = args.foldLeft((Vector.empty[Pos[LinkedPhase.Pattern[Pos]]], seen)) { case ((acc, s), arg) =>
          val (linkedArg, nextS) = linkPatternWithSeen(arg, depth, scopeBindings, scope, s)
          (acc :+ linkedArg, nextS)
        }
        (Pos(LinkedPhase.Pattern.Product(ascribeTypeIdent(typeId, scope), linkedArgs), pattern.begin, pattern.end), finalSeen)

      case DesugaredPhase.Pattern.Error(err) =>
        (Pos(LinkedPhase.Pattern.Error(err), pattern.begin, pattern.end), seen)
    }
  }

  private[semantics] def linkFormalParamGroups(paramGroups: Vector[Pos[DesugaredPhase.FormalParameterGroup[Pos]]],
                                               scope: UnifiedScope): (Vector[UnifiedScopeBinding], Vector[Pos[LinkedPhase.FormalParameterGroup[Pos]]]) = {
    case class ParamAcc(bindings: Vector[UnifiedScopeBinding],
                        seen: Set[String],
                        linkedGroups: Vector[Pos[LinkedPhase.FormalParameterGroup[Pos]]])

    val initial = ParamAcc(Vector.empty, Set.empty, Vector.empty)
    val res = paramGroups.foldLeft(initial) { (acc, group) =>
      case class GroupAcc(bindings: Vector[UnifiedScopeBinding],
                          seen: Set[String],
                          linkedParams: Vector[Pos[LinkedPhase.FormalParameter[Pos]]])

      val gInitial = GroupAcc(acc.bindings, acc.seen, Vector.empty)
      val gRes = group.value.parameters.foldLeft(gInitial) { (pAcc, p) =>
        val paramName = p.value.name.value.name
        val slot = pAcc.bindings.length
        val linkedTyp = ascribeTypeIdent(p.value.typ, scope)
        if (pAcc.seen.contains(paramName)) {
          val linkedIdent = posIdent(LinkedInfo.Error(SemanticError.DuplicateDefinition(paramName)), p.value.name.begin, p.value.name.end)
          val linkedDefault = p.value.default.fold[Option[Pos[LinkedPhase.Expression[Pos]]]](None) { d =>
            Some(linkPosExpression(d, UnifiedScope.empty))
          }
          val linkedP = Pos(LinkedPhase.FormalParameter(linkedIdent, linkedTyp, linkedDefault, p.value.callByName), p.begin, p.end)
          pAcc.copy(linkedParams = pAcc.linkedParams :+ linkedP)
        } else {
          val binding = UnifiedScopeBinding(paramName, slot, LocalBindingKind.Parameter, None)
          val linkedIdent = posIdent(LinkedInfo.Local(0, slot, paramName, LocalBindingKind.Parameter), p.value.name.begin, p.value.name.end)
          val linkedDefault = p.value.default.fold[Option[Pos[LinkedPhase.Expression[Pos]]]](None) { d =>
            Some(linkPosExpression(d, UnifiedScope.empty))
          }
          val linkedP = Pos(LinkedPhase.FormalParameter(linkedIdent, linkedTyp, linkedDefault, p.value.callByName), p.begin, p.end)
          GroupAcc(pAcc.bindings :+ binding, pAcc.seen + paramName, pAcc.linkedParams :+ linkedP)
        }
      }

      val linkedVariadic = group.value.variadic.fold[Option[Pos[LinkedPhase.FormalParameter[Pos]]]](None) { v =>
        val vName = v.value.name.value.name
        val vSlot = gRes.bindings.length
        val vIdent = posIdent(LinkedInfo.Local(0, vSlot, vName, LocalBindingKind.Parameter), v.value.name.begin, v.value.name.end)
        val linkedVTyp = ascribeTypeIdent(v.value.typ, scope)
        val vDefault = v.value.default.fold[Option[Pos[LinkedPhase.Expression[Pos]]]](None) { d =>
          Some(linkPosExpression(d, UnifiedScope.empty))
        }
        Some(Pos(LinkedPhase.FormalParameter(vIdent, linkedVTyp, vDefault, v.value.callByName), v.begin, v.end))
      }

      val variadicBinding = group.value.variadic.fold(Vector.empty[UnifiedScopeBinding]) { v =>
        val vName = v.value.name.value.name
        val vSlot = gRes.bindings.length
        Vector(UnifiedScopeBinding(vName, vSlot, LocalBindingKind.Parameter, None))
      }

      val linkedGroup = Pos(LinkedPhase.FormalParameterGroup(gRes.linkedParams, linkedVariadic), group.begin, group.end)
      ParamAcc(gRes.bindings ++ variadicBinding, gRes.seen, acc.linkedGroups :+ linkedGroup)
    }
    (res.bindings, res.linkedGroups)
  }

  private[semantics] def ascribeTypeIdent(ti: Pos[TypeIdentifier[Pos]],
                                          scope: UnifiedScope): Pos[LinkedPhase.TypeIdent[Pos]] = {
    val resolved = resolveTypeIdentifier(ti.value, scope)
    Pos(resolved, ti.begin, ti.end)
  }

  private def resolveTypeIdentifier(ti: TypeIdentifier[Pos],
                                    scope: UnifiedScope): Either[TypeResolutionError, ProperType[TypeId]] = {
    ti match {
      case TypeIdentifier.Name(name) =>
        resolveNamedType(Vector(name.value.name))

      case TypeIdentifier.Select(qualifier, name) =>
        extractTypeNameSegments(qualifier.value) match {
          case Some(segments) => resolveNamedType(segments :+ name.value.name)
          case None => Left(TypeResolutionError.UnknownType(name.value.name))
        }

      case TypeIdentifier.Applied(qualifier, args) =>
        resolveAppliedType(qualifier.value, args, scope)

      case TypeIdentifier.Function(params, result) =>
        resolveFunctionType(params, result, scope)

      case TypeIdentifier.Conjunction(conjunctionType, components) =>
        resolveConjunctionType(conjunctionType, components, scope)

      case TypeIdentifier.Tuple(elements) =>
        resolveTupleType(elements, scope)

      case TypeIdentifier.Singleton(path) =>
        resolveSingletonType(path.value, scope)
    }
  }

  private def resolveSingletonType(path: TypeIdentifier[Pos],
                                   scope: UnifiedScope): Either[TypeResolutionError, ProperType[TypeId]] = {
    extractTypeNameSegments(path) match {
      case None =>
        Left(TypeResolutionError.InvalidSingletonPath("<complex path>"))

      case Some(segments) if segments.size == 1 =>
        val name = segments.head
        if (scope.isDisallowedSelfRef(name)) {
          Left(TypeResolutionError.RecursiveReference(name))
        } else if (scope.isFutureInBlock(name)) {
          Left(TypeResolutionError.ForwardReference(name))
        } else {
          scope.lookup(name) match {
            case Some((depth, binding)) =>
              Right(Type.Singleton(TermSymbolId.Local(name, depth, binding.slot)))
            case None =>
              resolveStaticTermSingleton(segments)
          }
        }

      case Some(segments) =>
        resolveStaticTermSingleton(segments)
    }
  }

  private def resolveStaticTermSingleton(segments: Vector[String]): Either[TypeResolutionError, ProperType[TypeId]] = {
    val fullName = segments.mkString(".")
    val parsedName: Option[QualifiedName] =
      if (segments.size == 1) {
        Some(QualifiedName.tryParsePartial(segments.head).fold(_ => QualifiedName.local(Name(segments.head)), identity))
      } else {
        QualifiedName.tryParsePartial(fullName).fold(_ => QualifiedName.tryParseFull(fullName).toOption, p => Some(p))
      }

    parsedName match {
      case None =>
        Left(TypeResolutionError.UnknownTerm(fullName))
      case Some(qName) =>
        val resolvedNames = methodResolver.resolveStaticTermSymbols(qName, importScope)
        resolvedNames match {
          case Nil =>
            Left(TypeResolutionError.UnknownTerm(fullName))
          case resolvedName :: Nil =>
            Right(Type.Singleton(TermSymbolId.Static(resolvedName)))
          case multiple =>
            Left(TypeResolutionError.AmbiguousTerm(fullName, multiple.size))
        }
    }
  }

  private def extractTypeNameSegments(ti: TypeIdentifier[Pos]): Option[Vector[String]] = {
    ti match {
      case TypeIdentifier.Name(name) =>
        Some(Vector(name.value.name))

      case TypeIdentifier.Select(qualifier, name) =>
        extractTypeNameSegments(qualifier.value) match {
          case Some(segments) => Some(segments :+ name.value.name)
          case None => None
        }

      case _ =>
        None
    }
  }

  private def lookupType(segments: Vector[String]): Either[TypeResolutionError, Type[TypeId]] = {
    val fullName = segments.mkString(".")
    val parsedName: Option[QualifiedName] =
      if (segments.size == 1) {
        Some(QualifiedName.tryParsePartial(segments.head).fold(_ => QualifiedName.local(Name(segments.head)), identity))
      } else {
        QualifiedName.tryParsePartial(fullName).fold(_ => QualifiedName.tryParseFull(fullName).toOption, p => Some(p))
      }
    parsedName match {
      case None =>
        Left(TypeResolutionError.UnknownType(fullName))
      case Some(qName) =>
        typeNameIndex.resolve(qName, importScope) match {
          case Nil => Left(TypeResolutionError.UnknownType(fullName))
          case entry :: Nil => Right(entry.value)
          case multiple => Left(TypeResolutionError.AmbiguousType(fullName, multiple.size))
        }
    }
  }

  private def resolveNamedType(segments: Vector[String]): Either[TypeResolutionError, ProperType[TypeId]] = {
    lookupType(segments) match {
      case Left(err) => Left(err)
      case Right(pt: ProperType[TypeId]) => Right(pt)
      case Right(_) => Left(TypeResolutionError.NotAProperType(segments.mkString(".")))
    }
  }

  private def resolveAppliedType(qualifier: TypeIdentifier[Pos],
                                 args: ::[Pos[TypeIdentifier[Pos]]],
                                 scope: UnifiedScope): Either[TypeResolutionError, ProperType[TypeId]] = {
    extractTypeNameSegments(qualifier) match {
      case None =>
        Left(TypeResolutionError.UnknownType("<applied type>"))

      case Some(segments) =>
        val fullName = segments.mkString(".")
        lookupType(segments) match {
          case Left(err) => Left(err)
          case Right(ctor: Type.Constructor[TypeId]) =>
            sequenceTypeIdents(args.toVector, scope) match {
              case Left(err) => Left(err)
              case Right(argTypes) =>
                if (argTypes.length == ctor.parameters.length) {
                  Right(TypeApplier.fromNode(ctor).applyAllFromSeq(argTypes))
                } else {
                  Left(TypeResolutionError.WrongArity(fullName, ctor.parameters.length, argTypes.length))
                }
            }
          case Right(_) =>
            Left(TypeResolutionError.NotApplicable(fullName))
        }
    }
  }

  private def resolveFunctionType(params: Vector[Pos[TypeIdentifier[Pos]]],
                                  result: Pos[TypeIdentifier[Pos]],
                                  scope: UnifiedScope): Either[TypeResolutionError, ProperType[TypeId]] = {
    sequenceTypeIdents(params, scope) match {
      case Left(err) => Left(err)
      case Right(paramTypes) =>
        resolveTypeIdentifier(result.value, scope) match {
          case Left(err) => Left(err)
          case Right(resultType) => Right(Type.function(paramTypes: _*)(resultType))
        }
    }
  }

  private def resolveConjunctionType(conjunctionType: ConjunctionType,
                                     components: Vector[Pos[TypeIdentifier[Pos]]],
                                     scope: UnifiedScope): Either[TypeResolutionError, ProperType[TypeId]] = {
    sequenceTypeIdents(components, scope) match {
      case Left(err) => Left(err)
      case Right(types) =>
        types match {
          case Vector() => Left(TypeResolutionError.UnknownType("<empty conjunction>"))
          case Vector(single) => Right(single)
          case first +: second +: rest =>
            conjunctionType match {
              case ConjunctionType.Union => Right(Type.union(first, second, rest: _*))
              case ConjunctionType.Intersection => Right(Type.intersection(first, second, rest: _*))
            }
          case _ => Left(TypeResolutionError.UnknownType("<invalid conjunction>"))
        }
    }
  }

  private def resolveTupleType(elements: Vector[Pos[TypeIdentifier[Pos]]],
                               scope: UnifiedScope): Either[TypeResolutionError, ProperType[TypeId]] = {
    sequenceTypeIdents(elements, scope) match {
      case Left(err) => Left(err)
      case Right(types) =>
        types match {
          case Vector() => Right(Type.unit)
          case Vector(single) => Right(single)
          case first +: second +: rest => Right(Type.tuple(first, second, rest: _*))
          case _ => Left(TypeResolutionError.UnknownType("<invalid tuple>"))
        }
    }
  }

  private def sequenceTypeIdents(items: Vector[Pos[TypeIdentifier[Pos]]],
                                 scope: UnifiedScope): Either[TypeResolutionError, Vector[ProperType[TypeId]]] =
    items.foldLeft(Right(Vector.empty[ProperType[TypeId]]): Either[TypeResolutionError, Vector[ProperType[TypeId]]]) { (acc, item) =>
      acc match {
        case Left(err) => Left(err)
        case Right(types) =>
          resolveTypeIdentifier(item.value, scope) match {
            case Left(err) => Left(err)
            case Right(t) => Right(types :+ t)
          }
      }
    }

  private def currentFuture(scope: UnifiedScope): Set[String] =
    scope.frames.headOption.fold(Set.empty[String])(_.futureInBlock)

  private def currentDisallowed(scope: UnifiedScope): Set[String] =
    scope.frames.headOption.fold(Set.empty[String])(_.disallowedSelfRefs)

  /**
   * Moves sentinel sets onto the new innermost frame so all-frames queries match the former merged-set parameters.
   */
  private def pushBindingFrame(scope: UnifiedScope,
                               bindings: Vector[UnifiedScopeBinding],
                               futureInBlock: Set[String],
                               disallowedSelfRefs: Set[String]): UnifiedScope = {
    val cleared = scope.frames match {
      case Nil => scope
      case _ => scope.modifyCurrentFrame(f => f.copy(futureInBlock = Set.empty, disallowedSelfRefs = Set.empty))
    }
    cleared.pushFrame(ScopeFrame(bindings, futureInBlock, disallowedSelfRefs))
  }

  private def posIdent(info: LinkedInfo, begin: CharIndex, end: CharIndex): Pos[LinkedPhase.Ident] =
    Pos(info, begin, end)
}

package software.kes.scaletta.internal.builtins

import software.kes.scaletta.api._
import software.kes.scaletta.internal.runtime.CoreTypes
import software.kes.scaletta.internal.symbols.{SignatureQuery, SignatureQueryParameter}
import software.kes.scaletta.internal.types._

object OverloadTable {
  private final case class MatchedCandidate(original: NativeFunctionDefinition,
                                            specialized: NativeFunctionDefinition)

  private final case class ParamComparison(compatible: Boolean,
                                           advantage: Boolean)

  private def compareParameterTypes(typeUniverse: TypeUniverse,
                                    t1: Type[TypeId],
                                    t2: Type[TypeId]): ParamComparison = {
    if (t1.isGround && !t2.isGround) {
      ParamComparison(compatible = true, advantage = true)
    } else if ((t1.isGround && t2.isGround) || (!t1.isGround && !t2.isGround)) {
      val isSub = typeUniverse.hierarchy.isSubtype(t1, t2)
      ParamComparison(compatible = isSub, advantage = isSub && t1 != t2)
    } else {
      ParamComparison(compatible = false, advantage = false)
    }
  }

  /**
   * Disambiguates an applicable candidate set by finding the unique most-specific definition.
   */
  def resolveBestMatch(typeUniverse: TypeUniverse,
                       candidates: Vector[NativeFunctionDefinition]): Either[ResolutionError, NativeFunctionDefinition] = {
    if (candidates.isEmpty) {
      Left(ResolutionError.NotFound)
    } else if (candidates.size == 1) {
      Right(candidates.head)
    } else {
      val bests = candidates.foldLeft(Vector.empty[NativeFunctionDefinition]) { (acc, c1) =>
        val isDominated = candidates.exists(c2 => c1 != c2 && isMoreSpecific(typeUniverse, c2, c1))
        if (!isDominated) acc :+ c1 else acc
      }

      val distinctBests = bests.foldLeft(Vector.empty[NativeFunctionDefinition]) { (acc, c) =>
        if (acc.contains(c)) acc else acc :+ c
      }
      if (distinctBests.isEmpty) {
        Left(ResolutionError.NotFound)
      } else if (distinctBests.size == 1) {
        Right(distinctBests.head)
      } else {
        Left(ResolutionError.Ambiguous)
      }
    }
  }

  def resolveBestMatch(typeUniverse: TypeUniverse,
                       candidates: List[NativeFunctionDefinition]): Either[ResolutionError, NativeFunctionDefinition] =
    resolveBestMatch(typeUniverse, candidates.toVector)

  /**
   * Resolves a static or local function call site given candidate definitions and argument types.
   */
  def resolveFunctionCall(typeUniverse: TypeUniverse,
                          candidates: Vector[NativeFunctionDefinition],
                          argTypes: Vector[Vector[ProperType[TypeId]]],
                          initialSubs: Map[Type.Variable, ProperType[TypeId]] = Map.empty,
                          expectedReturnType: Option[ProperType[TypeId]] = None): Either[ResolutionError, NativeFunctionDefinition] = {
    var firstUnresolvedError: Option[ResolutionError.UnresolvedTypeParameter] = None

    val exactMatches = candidates.foldLeft(Vector.empty[MatchedCandidate]) { (acc, c) =>
      if (isGroundCandidate(c)) {
        if (isApplicable(typeUniverse, c, argTypes)) acc :+ MatchedCandidate(c, c) else acc
      } else {
        isApplicablePolymorphic(typeUniverse, c, argTypes, initialSubs, expectedReturnType) match {
          case Right(spec) => acc :+ MatchedCandidate(c, spec)
          case Left(err: ResolutionError.UnresolvedTypeParameter) =>
            if (firstUnresolvedError.isEmpty) firstUnresolvedError = Some(err)
            acc
          case Left(_) => acc
        }
      }
    }
    if (exactMatches.nonEmpty) {
      val minDefaults = exactMatches.map(m => countDefaults(m.original, argTypes)).min
      val bestByDefaultCount = exactMatches.filter(m => countDefaults(m.original, argTypes) == minDefaults)

      val bests = bestByDefaultCount.foldLeft(Vector.empty[MatchedCandidate]) { (acc, m1) =>
        val isDominated = bestByDefaultCount.exists(m2 => m1.original != m2.original && isMoreSpecific(typeUniverse, m2.original, m1.original))
        if (!isDominated) acc :+ m1 else acc
      }
      val distinctBests = bests.foldLeft(Vector.empty[MatchedCandidate]) { (acc, m) =>
        if (acc.exists(_.specialized == m.specialized)) acc else acc :+ m
      }
      if (distinctBests.isEmpty) {
        Left(ResolutionError.NotFound)
      } else if (distinctBests.size == 1) {
        Right(distinctBests.head.specialized)
      } else {
        Left(ResolutionError.Ambiguous)
      }
    } else {
      val conversionMatches = candidates.foldLeft(Vector.empty[MatchedCandidate]) { (acc, c) =>
        if (isGroundCandidate(c)) {
          if (isApplicableWithConversions(typeUniverse, c, argTypes)) acc :+ MatchedCandidate(c, c) else acc
        } else {
          isApplicablePolymorphicWithConversions(typeUniverse, c, argTypes, initialSubs, expectedReturnType) match {
            case Right(spec) => acc :+ MatchedCandidate(c, spec)
            case Left(err: ResolutionError.UnresolvedTypeParameter) =>
              if (firstUnresolvedError.isEmpty) firstUnresolvedError = Some(err)
              acc
            case Left(_) => acc
          }
        }
      }
      if (conversionMatches.isEmpty) {
        firstUnresolvedError.fold[Either[ResolutionError, NativeFunctionDefinition]](Left(ResolutionError.NotFound))(Left(_))
      } else {
        val withCosts = conversionMatches.foldLeft(Vector.empty[(MatchedCandidate, Int)]) { (acc, m) =>
          acc :+ (m, calculateTotalCost(typeUniverse, m.specialized, argTypes))
        }
        val minCost = withCosts.map(_._2).min
        val bestByCost = withCosts.foldLeft(Vector.empty[MatchedCandidate]) { (acc, pair) =>
          if (pair._2 == minCost) acc :+ pair._1 else acc
        }
        val minDefaults = bestByCost.map(m => countDefaults(m.original, argTypes)).min
        val bestByDefaultCount = bestByCost.filter(m => countDefaults(m.original, argTypes) == minDefaults)

        val bests = bestByDefaultCount.foldLeft(Vector.empty[MatchedCandidate]) { (acc, m1) =>
          val isDominated = bestByDefaultCount.exists(m2 => m1.original != m2.original && isMoreSpecific(typeUniverse, m2.original, m1.original))
          if (!isDominated) acc :+ m1 else acc
        }
        val distinctBests = bests.foldLeft(Vector.empty[MatchedCandidate]) { (acc, m) =>
          if (acc.exists(_.specialized == m.specialized)) acc else acc :+ m
        }
        if (distinctBests.isEmpty) {
          Left(ResolutionError.NotFound)
        } else if (distinctBests.size == 1) {
          Right(distinctBests.head.specialized)
        } else {
          Left(ResolutionError.Ambiguous)
        }
      }
    }
  }

  /**
   * Resolves an instance method call site given candidate definitions, receiver type, and argument types.
   */
  def resolveMethodCall(typeUniverse: TypeUniverse,
                        candidates: Vector[NativeFunctionDefinition],
                        receiverType: ProperType[TypeId],
                        argTypes: Vector[Vector[ProperType[TypeId]]],
                        initialSubs: Map[Type.Variable, ProperType[TypeId]] = Map.empty,
                        expectedReturnType: Option[ProperType[TypeId]] = None): Either[ResolutionError, NativeFunctionDefinition] = {
    val effectiveArgTypes = if (argTypes.isEmpty) {
      Vector(Vector(receiverType))
    } else {
      (receiverType +: argTypes.head) +: argTypes.tail
    }
    resolveFunctionCall(typeUniverse, candidates, effectiveArgTypes, initialSubs, expectedReturnType)
  }

  private def isGroundCandidate(definition: NativeFunctionDefinition): Boolean = {
    definition.returnType.isGround && definition.paramGroups.forall { g =>
      g.params.forall(_.typ.isGround) && g.variadic.fold(true)(_.typ.isGround)
    }
  }

  private def isSingleEmptyParamGroup(definition: NativeFunctionDefinition): Boolean = {
    definition.paramGroups.size == 1 && definition.paramGroups.head.params.isEmpty && definition.paramGroups.head.variadic.isEmpty
  }

  private def countDefaults(definition: NativeFunctionDefinition,
                            argTypes: Vector[Vector[ProperType[TypeId]]]): Int = {
    if (argTypes.isEmpty && isSingleEmptyParamGroup(definition)) {
      0
    } else {
      definition.paramGroups.zip(argTypes).foldLeft(0) { case (acc, (formalGroup, argGroup)) =>
        if (argGroup.size < formalGroup.params.size) {
          acc + (formalGroup.params.size - argGroup.size)
        } else {
          acc
        }
      }
    }
  }

  private def countQueryDefaults(definition: NativeFunctionDefinition,
                                 query: SignatureQuery): Int = {
    if (query.groups.isEmpty && isSingleEmptyParamGroup(definition)) {
      0
    } else {
      definition.paramGroups.zip(query.groups).foldLeft(0) { case (acc, (formalGroup, queryGroup)) =>
        if (queryGroup.parameters.size < formalGroup.params.size) {
          acc + (formalGroup.params.size - queryGroup.parameters.size)
        } else {
          acc
        }
      }
    }
  }

  private def isApplicablePolymorphic(typeUniverse: TypeUniverse,
                                      definition: NativeFunctionDefinition,
                                      argTypes: Vector[Vector[ProperType[TypeId]]],
                                      initialSubs: Map[Type.Variable, ProperType[TypeId]],
                                      expectedReturnType: Option[ProperType[TypeId]]): Either[ResolutionError, NativeFunctionDefinition] =
    matchPolymorphicCandidate(typeUniverse, definition, argTypes, allowConversions = false, initialSubs, expectedReturnType)

  private def isApplicablePolymorphicWithConversions(typeUniverse: TypeUniverse,
                                                     definition: NativeFunctionDefinition,
                                                     argTypes: Vector[Vector[ProperType[TypeId]]],
                                                     initialSubs: Map[Type.Variable, ProperType[TypeId]],
                                                     expectedReturnType: Option[ProperType[TypeId]]): Either[ResolutionError, NativeFunctionDefinition] =
    matchPolymorphicCandidate(typeUniverse, definition, argTypes, allowConversions = true, initialSubs, expectedReturnType)

  private def matchPolymorphicCandidate(typeUniverse: TypeUniverse,
                                        definition: NativeFunctionDefinition,
                                        argTypes: Vector[Vector[ProperType[TypeId]]],
                                        allowConversions: Boolean,
                                        initialSubs: Map[Type.Variable, ProperType[TypeId]],
                                        expectedReturnType: Option[ProperType[TypeId]]): Either[ResolutionError, NativeFunctionDefinition] = {
    val singleEmptyMatch = argTypes.isEmpty && isSingleEmptyParamGroup(definition)
    if (!singleEmptyMatch && definition.paramGroups.size != argTypes.size) {
      Left(ResolutionError.NotFound)
    } else {
      val aritiesMatch = singleEmptyMatch || definition.paramGroups.zip(argTypes).forall { case (formalGroup, argGroup) =>
        formalGroup.variadic match {
          case Some(_) =>
            if (argGroup.size >= formalGroup.params.size) {
              true
            } else {
              formalGroup.params.drop(argGroup.size).forall(_.default.isDefined)
            }
          case None =>
            argGroup.size <= formalGroup.params.size &&
              formalGroup.params.drop(argGroup.size).forall(_.default.isDefined)
        }
      }

      if (!aritiesMatch) {
        Left(ResolutionError.NotFound)
      } else {
        def processGroup(formalGroup: ParameterGroup,
                         argGroup: Vector[ProperType[TypeId]],
                         initialSubs: Map[Type.Variable, ProperType[TypeId]]): Option[Map[Type.Variable, ProperType[TypeId]]] = {
          val (fixedArgs, varArgs) = argGroup.splitAt(formalGroup.params.size)

          val fixedResult = formalGroup.params.zip(fixedArgs).foldLeft(Option(initialSubs)) {
            case (Some(currentSubs), (param, arg)) =>
              val currentParamType = TypeUnification.instantiate(param.typ, currentSubs)
              if (!currentParamType.isGround) {
                TypeUnification.unify(currentParamType, arg, currentSubs, Some(typeUniverse.hierarchy)) match {
                  case Some(newSubs) =>
                    val postType = TypeUnification.instantiate(currentParamType, newSubs)
                    if (checkArgCompatibility(typeUniverse, arg, postType, allowConversions)) {
                      Some(newSubs)
                    } else {
                      None
                    }
                  case None => None
                }
              } else {
                if (checkArgCompatibility(typeUniverse, arg, currentParamType, allowConversions)) {
                  Some(currentSubs)
                } else {
                  None
                }
              }
            case (None, _) => None
          }

          formalGroup.variadic match {
            case Some(v) =>
              fixedResult match {
                case Some(fixedSubs) =>
                  if (varArgs.isEmpty) {
                    Some(fixedSubs)
                  } else {
                    val currentVarType = TypeUnification.instantiate(v.typ, fixedSubs)
                    val varLub = typeUniverse.hierarchy.lub(varArgs)
                    val varSubsOpt = if (!currentVarType.isGround) {
                      TypeUnification.unify(currentVarType, varLub, fixedSubs, Some(typeUniverse.hierarchy))
                    } else {
                      Some(fixedSubs)
                    }
                    varSubsOpt match {
                      case Some(varSubs) =>
                        val postVarType = TypeUnification.instantiate(v.typ, varSubs)
                        val allCompatible = varArgs.forall { arg =>
                          checkArgCompatibility(typeUniverse, arg, postVarType, allowConversions)
                        }
                        if (allCompatible) Some(varSubs) else None
                      case None => None
                    }
                  }
                case None => None
              }
            case None =>
              fixedResult
          }
        }

        val allGroupsResult = if (singleEmptyMatch) {
          Some(initialSubs)
        } else {
          definition.paramGroups.zip(argTypes).foldLeft(Option(initialSubs)) {
            case (Some(subs), (formalGroup, argGroup)) =>
              processGroup(formalGroup, argGroup, subs)
            case (None, _) => None
          }
        }

        allGroupsResult match {
          case Some(subs) =>
            val contextualSubs = expectedReturnType match {
              case Some(expected) =>
                val instantiatedRet = TypeUnification.instantiate(definition.returnType, subs)
                if (!instantiatedRet.isGround) {
                  TypeUnification.unify(instantiatedRet, expected, subs, Some(typeUniverse.hierarchy)).getOrElse(subs)
                } else {
                  subs
                }
              case None =>
                subs
            }

            val allVars = TypeUnification.extractVariables(definition)
            val unconstrainedVars = allVars.filterNot(contextualSubs.contains)
            val unconstrainedSorted = unconstrainedVars.toVector.sortBy(_.paramIndex)
            val excludeVariadicGroups = if (singleEmptyMatch) {
              definition.paramGroups.indices.toSet
            } else {
              definition.paramGroups.zip(argTypes).zipWithIndex.foldLeft(Set.empty[Int]) {
                case (acc, ((formalGroup, argGroup), gIdx)) =>
                  if (formalGroup.variadic.isDefined && argGroup.size <= formalGroup.params.size) {
                    acc + gIdx
                  } else {
                    acc
                  }
              }
            }
            val groundedSubsRes = unconstrainedSorted.foldLeft[Either[ResolutionError, Map[Type.Variable, ProperType[TypeId]]]](Right(contextualSubs)) { (accRes, v) =>
              accRes.flatMap { currSubs =>
                val variance = TypeUnification.computeVariableVariance(definition, v, excludeVariadicGroups)
                variance match {
                  case Variance.Covariant =>
                    Right(currSubs + (v -> CoreTypes.NothingT))
                  case Variance.Contravariant =>
                    Right(currSubs + (v -> CoreTypes.AnyT))
                  case Variance.Invariant =>
                    Left(ResolutionError.UnresolvedTypeParameter(v))
                }
              }
            }

            groundedSubsRes match {
              case Right(finalSubs) =>
                val finalReturnType = TypeUnification.instantiate(definition.returnType, finalSubs)
                val instantiatedParamGroups = definition.paramGroups.foldLeft(Vector.empty[ParameterGroup]) { (acc, g) =>
                  val instantiatedParams = g.params.foldLeft(Vector.empty[FormalParameter]) { (pAcc, p) =>
                    pAcc :+ p.copy(typ = TypeUnification.instantiate(p.typ, finalSubs))
                  }
                  val instantiatedVariadic = g.variadic match {
                    case Some(v) => Some(v.copy(typ = TypeUnification.instantiate(v.typ, finalSubs)))
                    case None => None
                  }
                  acc :+ ParameterGroup(instantiatedParams, instantiatedVariadic)
                }

                val allParamsGround = instantiatedParamGroups.forall { g =>
                  g.params.forall(_.typ.isGround) && g.variadic.fold(true)(_.typ.isGround)
                }

                if (finalReturnType.isGround && allParamsGround) {
                  Right(definition.copy(
                    paramGroups = instantiatedParamGroups,
                    returnType = finalReturnType
                  ))
                } else {
                  Left(ResolutionError.NotFound)
                }
              case Left(err) => Left(err)
            }
          case None => Left(ResolutionError.NotFound)
        }
      }
    }
  }

  private def checkArgCompatibility(typeUniverse: TypeUniverse,
                                    arg: ProperType[TypeId],
                                    target: ProperType[TypeId],
                                    allowConversions: Boolean): Boolean = {
    if (typeUniverse.hierarchy.isSubtype(arg, target)) {
      true
    } else if (allowConversions) {
      TypeConversionGraph.conversionRelation(arg, target) != TypeConversion.None
    } else {
      false
    }
  }

  private def isApplicable(typeUniverse: TypeUniverse,
                           definition: NativeFunctionDefinition,
                           argTypes: Vector[Vector[ProperType[TypeId]]]): Boolean = {
    if (argTypes.isEmpty && isSingleEmptyParamGroup(definition)) {
      true
    } else if (definition.paramGroups.size != argTypes.size) {
      false
    } else {
      definition.paramGroups.zip(argTypes).forall { case (formalGroup, argGroup) =>
        formalGroup.variadic match {
          case Some(v) =>
            if (argGroup.size >= formalGroup.params.size) {
              val (fixedArgs, varArgs) = argGroup.splitAt(formalGroup.params.size)
              formalGroup.params.zip(fixedArgs).forall { case (param, arg) =>
                typeUniverse.hierarchy.isSubtype(arg, param.typ)
              } && varArgs.forall(arg => typeUniverse.hierarchy.isSubtype(arg, v.typ))
            } else {
              val (suppliedParams, omittedParams) = formalGroup.params.splitAt(argGroup.size)
              omittedParams.forall(_.default.isDefined) &&
                suppliedParams.zip(argGroup).forall { case (param, arg) =>
                  typeUniverse.hierarchy.isSubtype(arg, param.typ)
                }
            }
          case None =>
            argGroup.size <= formalGroup.params.size && {
              val (suppliedParams, omittedParams) = formalGroup.params.splitAt(argGroup.size)
              omittedParams.forall(_.default.isDefined) &&
                suppliedParams.zip(argGroup).forall { case (param, arg) =>
                  typeUniverse.hierarchy.isSubtype(arg, param.typ)
                }
            }
        }
      }
    }
  }

  private def isApplicableWithConversions(typeUniverse: TypeUniverse,
                                          definition: NativeFunctionDefinition,
                                          argTypes: Vector[Vector[ProperType[TypeId]]]): Boolean = {
    if (argTypes.isEmpty && isSingleEmptyParamGroup(definition)) {
      true
    } else if (definition.paramGroups.size != argTypes.size) {
      false
    } else {
      definition.paramGroups.zip(argTypes).forall { case (formalGroup, argGroup) =>
        formalGroup.variadic match {
          case Some(v) =>
            if (argGroup.size >= formalGroup.params.size) {
              val (fixedArgs, varArgs) = argGroup.splitAt(formalGroup.params.size)
              formalGroup.params.zip(fixedArgs).forall { case (param, arg) =>
                typeUniverse.hierarchy.isSubtype(arg, param.typ) ||
                  TypeConversionGraph.conversionRelation(arg, param.typ) != TypeConversion.None
              } && varArgs.forall { arg =>
                typeUniverse.hierarchy.isSubtype(arg, v.typ) ||
                  TypeConversionGraph.conversionRelation(arg, v.typ) != TypeConversion.None
              }
            } else {
              val (suppliedParams, omittedParams) = formalGroup.params.splitAt(argGroup.size)
              omittedParams.forall(_.default.isDefined) &&
                suppliedParams.zip(argGroup).forall { case (param, arg) =>
                  typeUniverse.hierarchy.isSubtype(arg, param.typ) ||
                    TypeConversionGraph.conversionRelation(arg, param.typ) != TypeConversion.None
                }
            }
          case None =>
            argGroup.size <= formalGroup.params.size && {
              val (suppliedParams, omittedParams) = formalGroup.params.splitAt(argGroup.size)
              omittedParams.forall(_.default.isDefined) &&
                suppliedParams.zip(argGroup).forall { case (param, arg) =>
                  typeUniverse.hierarchy.isSubtype(arg, param.typ) ||
                    TypeConversionGraph.conversionRelation(arg, param.typ) != TypeConversion.None
                }
            }
        }
      }
    }
  }

  private def calculateTotalCost(typeUniverse: TypeUniverse,
                                 definition: NativeFunctionDefinition,
                                 argTypes: Vector[Vector[ProperType[TypeId]]]): Int = {
    definition.paramGroups.zip(argTypes).foldLeft(0) { case (acc, (formalGroup, argGroup)) =>
      formalGroup.variadic match {
        case Some(v) =>
          if (argGroup.size >= formalGroup.params.size) {
            val (fixedArgs, varArgs) = argGroup.splitAt(formalGroup.params.size)
            val fixedCost = formalGroup.params.zip(fixedArgs).foldLeft(0) { case (acc2, (param, arg)) =>
              val cost = if (typeUniverse.hierarchy.isSubtype(arg, param.typ)) {
                0
              } else {
                TypeConversionGraph.conversionRelation(arg, param.typ).cost
              }
              acc2 + cost
            }
            val varCost = varArgs.foldLeft(0) { case (acc2, arg) =>
              val cost = if (typeUniverse.hierarchy.isSubtype(arg, v.typ)) {
                0
              } else {
                TypeConversionGraph.conversionRelation(arg, v.typ).cost
              }
              acc2 + cost
            }
            acc + fixedCost + varCost
          } else {
            val suppliedParams = formalGroup.params.take(argGroup.size)
            acc + suppliedParams.zip(argGroup).foldLeft(0) { case (acc2, (param, arg)) =>
              val cost = if (typeUniverse.hierarchy.isSubtype(arg, param.typ)) {
                0
              } else {
                TypeConversionGraph.conversionRelation(arg, param.typ).cost
              }
              acc2 + cost
            }
          }
        case None =>
          val suppliedParams = formalGroup.params.take(argGroup.size)
          val groupCost = suppliedParams.zip(argGroup).foldLeft(0) { case (acc2, (param, arg)) =>
            val cost = if (typeUniverse.hierarchy.isSubtype(arg, param.typ)) {
              0
            } else {
              TypeConversionGraph.conversionRelation(arg, param.typ).cost
            }
            acc2 + cost
          }
          acc + groupCost
      }
    }
  }

  def isMoreSpecific(typeUniverse: TypeUniverse,
                     v1: NativeFunctionDefinition,
                     v2: NativeFunctionDefinition): Boolean = {
    if (v1 == v2) {
      false
    } else if (v1.paramGroups.size != v2.paramGroups.size) {
      false
    } else {
      final case class Acc(compatible: Boolean, hasAdvantage: Boolean)

      val result = v1.paramGroups.zip(v2.paramGroups).foldLeft(Acc(compatible = true, hasAdvantage = false)) {
        case (acc, (g1, g2)) =>
          if (!acc.compatible) {
            acc
          } else {
            (g1.variadic, g2.variadic) match {
              case (None, None) =>
                val compatible = g1.params.size == g2.params.size &&
                  g1.params.zip(g2.params).forall { case (p1, p2) =>
                    compareParameterTypes(typeUniverse, p1.typ, p2.typ).compatible
                  }
                val advantage = compatible && g1.params.zip(g2.params).exists { case (p1, p2) =>
                  compareParameterTypes(typeUniverse, p1.typ, p2.typ).advantage
                }
                Acc(compatible, acc.hasAdvantage || advantage)

              case (None, Some(v2Var)) =>
                val compatible = g1.params.size >= g2.params.size && {
                  val (prefix, suffix) = g1.params.splitAt(g2.params.size)
                  prefix.zip(g2.params).forall { case (p1, p2) =>
                    compareParameterTypes(typeUniverse, p1.typ, p2.typ).compatible
                  } &&
                    suffix.forall(p => compareParameterTypes(typeUniverse, p.typ, v2Var.typ).compatible)
                }
                Acc(compatible, acc.hasAdvantage || compatible)

              case (Some(_), None) =>
                Acc(compatible = false, hasAdvantage = false)

              case (Some(v1Var), Some(v2Var)) =>
                val (prefix, suffix) = g1.params.splitAt(g2.params.size)
                val compatible = g1.params.size >= g2.params.size &&
                  prefix.zip(g2.params).forall { case (p1, p2) =>
                    compareParameterTypes(typeUniverse, p1.typ, p2.typ).compatible
                  } &&
                  suffix.forall(p => compareParameterTypes(typeUniverse, p.typ, v2Var.typ).compatible) &&
                  compareParameterTypes(typeUniverse, v1Var.typ, v2Var.typ).compatible
                val advantage = compatible && (
                  g1.params.size > g2.params.size ||
                    prefix.zip(g2.params).exists { case (p1, p2) =>
                      compareParameterTypes(typeUniverse, p1.typ, p2.typ).advantage
                    } ||
                    suffix.exists(p => compareParameterTypes(typeUniverse, p.typ, v2Var.typ).advantage) ||
                    compareParameterTypes(typeUniverse, v1Var.typ, v2Var.typ).advantage
                  )
                Acc(compatible, acc.hasAdvantage || advantage)
            }
          }
      }

      result.compatible && result.hasAdvantage
    }
  }
}

final case class OverloadTable(variations: List[NativeFunctionDefinition]) {
  def findCandidates(typeUniverse: TypeUniverse,
                     query: SignatureQuery): List[NativeFunctionDefinition] = {
    variations.foldLeft(List.empty[NativeFunctionDefinition]) { (acc, variation) =>
      val matches = if (query.groups.isEmpty && OverloadTable.isSingleEmptyParamGroup(variation)) {
        true
      } else {
        variation.paramGroups.size == query.groups.size &&
          variation.paramGroups.zip(query.groups).forall { case (formalGroup, queryGroup) =>
            formalGroup.variadic match {
              case Some(v) =>
                if (queryGroup.parameters.size >= formalGroup.params.size) {
                  val (fixedQuery, variadicQuery) = queryGroup.parameters.splitAt(formalGroup.params.size)
                  formalGroup.params.zip(fixedQuery).forall {
                    case (formalParam, SignatureQueryParameter.OfType(queryType)) =>
                      isParamCompatible(typeUniverse, queryType, formalParam.typ)
                    case (_, SignatureQueryParameter.Unknown) =>
                      true
                  } &&
                    variadicQuery.forall {
                      case SignatureQueryParameter.OfType(queryType) =>
                        isParamCompatible(typeUniverse, queryType, v.typ)
                      case SignatureQueryParameter.Unknown =>
                        true
                    }
                } else {
                  val (suppliedFormal, omittedFormal) = formalGroup.params.splitAt(queryGroup.parameters.size)
                  omittedFormal.forall(_.default.isDefined) &&
                    suppliedFormal.zip(queryGroup.parameters).forall {
                      case (formalParam, SignatureQueryParameter.OfType(queryType)) =>
                        isParamCompatible(typeUniverse, queryType, formalParam.typ)
                      case (_, SignatureQueryParameter.Unknown) =>
                        true
                    }
                }
              case None =>
                queryGroup.parameters.size <= formalGroup.params.size && {
                  val (suppliedFormal, omittedFormal) = formalGroup.params.splitAt(queryGroup.parameters.size)
                  omittedFormal.forall(_.default.isDefined) &&
                    suppliedFormal.zip(queryGroup.parameters).forall {
                      case (formalParam, SignatureQueryParameter.OfType(queryType)) =>
                        isParamCompatible(typeUniverse, queryType, formalParam.typ)
                      case (_, SignatureQueryParameter.Unknown) =>
                        true
                    }
                }
            }
          }
      }
      if (matches) acc :+ variation else acc
    }
  }

  def resolveBestMatch(typeUniverse: TypeUniverse,
                       query: SignatureQuery): Either[ResolutionError, NativeFunctionDefinition] = {
    val candidates = findCandidates(typeUniverse, query)
    if (candidates.nonEmpty) {
      val minDefaults = candidates.map(c => OverloadTable.countQueryDefaults(c, query)).min
      val bestByDefaults = candidates.filter(c => OverloadTable.countQueryDefaults(c, query) == minDefaults)
      OverloadTable.resolveBestMatch(typeUniverse, bestByDefaults)
    } else {
      val conversionCandidates = findCandidatesWithConversions(typeUniverse, query)
      if (conversionCandidates.isEmpty) {
        Left(ResolutionError.NotFound)
      } else {
        val withCosts = conversionCandidates.foldLeft(Vector.empty[(NativeFunctionDefinition, Int)]) { (acc, c) =>
          acc :+ (c, calculateTotalCost(typeUniverse, query, c))
        }
        val minCost = withCosts.map(_._2).min
        val bestByCost = withCosts.foldLeft(Vector.empty[NativeFunctionDefinition]) { (acc, pair) =>
          if (pair._2 == minCost) acc :+ pair._1 else acc
        }
        val minDefaults = bestByCost.map(c => OverloadTable.countQueryDefaults(c, query)).min
        val bestByDefaults = bestByCost.filter(c => OverloadTable.countQueryDefaults(c, query) == minDefaults)
        OverloadTable.resolveBestMatch(typeUniverse, bestByDefaults)
      }
    }
  }

  def resolveFunctionCall(typeUniverse: TypeUniverse,
                          argTypes: Vector[Vector[ProperType[TypeId]]]): Either[ResolutionError, NativeFunctionDefinition] =
    OverloadTable.resolveFunctionCall(typeUniverse, variations.toVector, argTypes)

  def resolveMethodCall(typeUniverse: TypeUniverse,
                        receiverType: ProperType[TypeId],
                        argTypes: Vector[Vector[ProperType[TypeId]]]): Either[ResolutionError, NativeFunctionDefinition] =
    OverloadTable.resolveMethodCall(typeUniverse, variations.toVector, receiverType, argTypes)

  def findCandidatesWithConversions(typeUniverse: TypeUniverse,
                                    query: SignatureQuery): List[NativeFunctionDefinition] = {
    variations.foldLeft(List.empty[NativeFunctionDefinition]) { (acc, variation) =>
      val matches = if (query.groups.isEmpty && OverloadTable.isSingleEmptyParamGroup(variation)) {
        true
      } else {
        variation.paramGroups.size == query.groups.size &&
          variation.paramGroups.zip(query.groups).forall { case (formalGroup, queryGroup) =>
            formalGroup.variadic match {
              case Some(v) =>
                if (queryGroup.parameters.size >= formalGroup.params.size) {
                  val (fixedQuery, variadicQuery) = queryGroup.parameters.splitAt(formalGroup.params.size)
                  formalGroup.params.zip(fixedQuery).forall {
                    case (formalParam, SignatureQueryParameter.OfType(queryType)) =>
                      isParamCompatibleWithConversions(typeUniverse, queryType, formalParam.typ)
                    case (_, SignatureQueryParameter.Unknown) =>
                      true
                  } &&
                    variadicQuery.forall {
                      case SignatureQueryParameter.OfType(queryType) =>
                        isParamCompatibleWithConversions(typeUniverse, queryType, v.typ)
                      case SignatureQueryParameter.Unknown =>
                        true
                    }
                } else {
                  val (suppliedFormal, omittedFormal) = formalGroup.params.splitAt(queryGroup.parameters.size)
                  omittedFormal.forall(_.default.isDefined) &&
                    suppliedFormal.zip(queryGroup.parameters).forall {
                      case (formalParam, SignatureQueryParameter.OfType(queryType)) =>
                        isParamCompatibleWithConversions(typeUniverse, queryType, formalParam.typ)
                      case (_, SignatureQueryParameter.Unknown) =>
                        true
                    }
                }
              case None =>
                queryGroup.parameters.size <= formalGroup.params.size && {
                  val (suppliedFormal, omittedFormal) = formalGroup.params.splitAt(queryGroup.parameters.size)
                  omittedFormal.forall(_.default.isDefined) &&
                    suppliedFormal.zip(queryGroup.parameters).forall {
                      case (formalParam, SignatureQueryParameter.OfType(queryType)) =>
                        isParamCompatibleWithConversions(typeUniverse, queryType, formalParam.typ)
                      case (_, SignatureQueryParameter.Unknown) =>
                        true
                    }
                }
            }
          }
      }
      if (matches) acc :+ variation else acc
    }
  }

  private def calculateTotalCost(typeUniverse: TypeUniverse,
                                 query: SignatureQuery,
                                 variation: NativeFunctionDefinition): Int = {
    variation.paramGroups.zip(query.groups).foldLeft(0) { case (acc, (formalGroup, queryGroup)) =>
      formalGroup.variadic match {
        case Some(v) =>
          if (queryGroup.parameters.size >= formalGroup.params.size) {
            val (fixedQuery, variadicQuery) = queryGroup.parameters.splitAt(formalGroup.params.size)
            val fixedCost = formalGroup.params.zip(fixedQuery).foldLeft(0) {
              case (acc2, (formalParam, SignatureQueryParameter.OfType(queryType))) =>
                val cost = if (isParamCompatible(typeUniverse, queryType, formalParam.typ)) {
                  0
                } else {
                  TypeConversionGraph.conversionRelation(queryType, formalParam.typ).cost
                }
                acc2 + cost
              case (acc2, (_, SignatureQueryParameter.Unknown)) =>
                acc2
            }
            val variadicCost = variadicQuery.foldLeft(0) {
              case (acc2, SignatureQueryParameter.OfType(queryType)) =>
                val cost = if (isParamCompatible(typeUniverse, queryType, v.typ)) {
                  0
                } else {
                  TypeConversionGraph.conversionRelation(queryType, v.typ).cost
                }
                acc2 + cost
              case (acc2, SignatureQueryParameter.Unknown) =>
                acc2
            }
            acc + fixedCost + variadicCost
          } else {
            val suppliedFormal = formalGroup.params.take(queryGroup.parameters.size)
            acc + suppliedFormal.zip(queryGroup.parameters).foldLeft(0) {
              case (acc2, (formalParam, SignatureQueryParameter.OfType(queryType))) =>
                val cost = if (isParamCompatible(typeUniverse, queryType, formalParam.typ)) {
                  0
                } else {
                  TypeConversionGraph.conversionRelation(queryType, formalParam.typ).cost
                }
                acc2 + cost
              case (acc2, (_, SignatureQueryParameter.Unknown)) =>
                acc2
            }
          }
        case None =>
          val suppliedFormal = formalGroup.params.take(queryGroup.parameters.size)
          acc + suppliedFormal.zip(queryGroup.parameters).foldLeft(0) {
            case (acc2, (formalParam, SignatureQueryParameter.OfType(queryType))) =>
              val cost = if (isParamCompatible(typeUniverse, queryType, formalParam.typ)) {
                0
              } else {
                TypeConversionGraph.conversionRelation(queryType, formalParam.typ).cost
              }
              acc2 + cost
            case (acc2, (_, SignatureQueryParameter.Unknown)) =>
              acc2
          }
      }
    }
  }

  private def isParamCompatible(typeUniverse: TypeUniverse,
                                queryType: Type[TypeId],
                                formalType: Type[TypeId]): Boolean = {
    if (formalType.isGround) {
      typeUniverse.hierarchy.isSubtype(queryType, formalType)
    } else {
      queryType match {
        case c: Type.Constructor[TypeId] =>
          formalType match {
            case Type.Applied(constructor, _) =>
              c == constructor || typeUniverse.hierarchy.isSubtype(c, constructor)
            case other =>
              c == other || typeUniverse.hierarchy.isSubtype(c, other)
          }
        case proper: ProperType[TypeId] =>
          TypeUnification.unify(formalType, proper, hierarchy = Some(typeUniverse.hierarchy)).isDefined ||
            typeUniverse.hierarchy.isSubtype(proper, formalType)
        case other =>
          typeUniverse.hierarchy.isSubtype(other, formalType)
      }
    }
  }

  private def isParamCompatibleWithConversions(typeUniverse: TypeUniverse,
                                               queryType: Type[TypeId],
                                               formalType: Type[TypeId]): Boolean = {
    isParamCompatible(typeUniverse, queryType, formalType) ||
      TypeConversionGraph.conversionRelation(queryType, formalType) != TypeConversion.None
  }
}

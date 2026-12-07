package software.kes.scaletta.internal.types

import software.kes.scaletta.api._
import software.kes.scaletta.internal.builtins.NativeFunctionDefinition
import software.kes.scaletta.util.{NonEmptyVector, SetTwoPlus, VectorTwoPlus}

object TypeUnification {
  /**
   * Structurally unifies a formal pattern type against an incoming concrete type.
   *
   * Enables zero-overhead signature matching without relying on mutable solver state.
   *
   * @param expected             Pattern type potentially containing [[Type.Variable]] references.
   * @param actual               Concrete or ground proper type to match against.
   * @param initialSubstitutions Existing variable bindings accumulated from earlier parameters or receiver matching.
   * @param hierarchy            Optional type hierarchy for subtyping relationship checks.
   * @return Some(updatedSubstitutions) if structural alignment and variable consistency succeed; None otherwise.
   */
  def unify(expected: Type[TypeId],
            actual: ProperType[TypeId],
            initialSubstitutions: Map[Type.Variable, ProperType[TypeId]] = Map.empty,
            hierarchy: Option[TypeHierarchy[TypeId]] = None): Option[Map[Type.Variable, ProperType[TypeId]]] = {
    expected match {
      case v: Type.Variable =>
        initialSubstitutions.get(v) match {
          case Some(existing) =>
            if (existing == actual) Some(initialSubstitutions)
            else hierarchy match {
              case Some(h) if h.isSubtype(actual, existing) => Some(initialSubstitutions)
              case _ => None
            }
          case None =>
            Some(initialSubstitutions + (v -> actual))
        }

      case Type.Applied(c1, args1) =>
        actual match {
          case Type.Applied(c2, args2) if c1 == c2 && args1.length == args2.length =>
            args1.toVector.zip(args2.toVector).foldLeft(Option(initialSubstitutions)) {
              case (Some(subs), (a1, a2)) =>
                a2.value match {
                  case p2: ProperType[TypeId] => unify(a1.value, p2, subs, hierarchy)
                  case _ => None
                }
              case (None, _) => None
            }
          case _ =>
            hierarchy match {
              case Some(h) =>
                val matchingAncestors = h.allAncestors(actual).foldLeft(Vector.empty[Type.Applied[TypeId]]) { (acc, anc) =>
                  anc match {
                    case app: Type.Applied[TypeId] if app.constructor == c1 && app.arguments.length == args1.length =>
                      acc :+ app
                    case _ =>
                      acc
                  }
                }
                matchingAncestors.headOption match {
                  case Some(ancestor) =>
                    args1.toVector.zip(ancestor.arguments.toVector).foldLeft(Option(initialSubstitutions)) {
                      case (Some(subs), (a1, a2)) =>
                        a2.value match {
                          case p2: ProperType[TypeId] => unify(a1.value, p2, subs, hierarchy)
                          case _ => None
                        }
                      case (None, _) => None
                    }
                  case None => None
                }
              case None => None
            }
        }

      case Type.Function(params1, res1) =>
        actual match {
          case Type.Function(params2, res2) if params1.length == params2.length =>
            val paramsResult = params1.zip(params2).foldLeft(Option(initialSubstitutions)) {
              case (Some(subs), (p1, p2)) => unify(p1, p2, subs, hierarchy)
              case (None, _) => None
            }
            paramsResult.fold[Option[Map[Type.Variable, ProperType[TypeId]]]](None)(subs => unify(res1, res2, subs, hierarchy))
          case _ => None
        }

      case Type.Tuple(elems1) =>
        actual match {
          case Type.Tuple(elems2) if elems1.length == elems2.length =>
            elems1.toVector.zip(elems2.toVector).foldLeft(Option(initialSubstitutions)) {
              case (Some(subs), (e1, e2)) => unify(e1, e2, subs, hierarchy)
              case (None, _) => None
            }
          case _ => None
        }

      case Type.Union(types1) =>
        actual match {
          case Type.Union(types2) => unifySetComponents(types1, types2, initialSubstitutions, hierarchy)
          case _ => None
        }

      case Type.Intersection(types1) =>
        actual match {
          case Type.Intersection(types2) => unifySetComponents(types1, types2, initialSubstitutions, hierarchy)
          case _ => None
        }

      case ground =>
        if (ground == actual) Some(initialSubstitutions)
        else hierarchy match {
          case Some(h) if h.isSubtype(actual, ground) => Some(initialSubstitutions)
          case _ => None
        }
    }
  }

  private def unifySetComponents(types1: SetTwoPlus[ProperType[TypeId]],
                                 types2: SetTwoPlus[ProperType[TypeId]],
                                 initialSubstitutions: Map[Type.Variable, ProperType[TypeId]],
                                 hierarchy: Option[TypeHierarchy[TypeId]]): Option[Map[Type.Variable, ProperType[TypeId]]] = {
    if (types1.size != types2.size) None
    else {
      val v1 = types1.toVector
      val v2 = types2.toVector

      def search(pIndex: Int,
                 available: Vector[ProperType[TypeId]],
                 currentSubs: Map[Type.Variable, ProperType[TypeId]]): Option[Map[Type.Variable, ProperType[TypeId]]] = {
        if (pIndex >= v1.length) Some(currentSubs)
        else {
          val p = v1(pIndex)
          available.indices.foldLeft(Option.empty[Map[Type.Variable, ProperType[TypeId]]]) { (found, i) =>
            found.fold {
              val c = available(i)
              unify(p, c, currentSubs, hierarchy).fold[Option[Map[Type.Variable, ProperType[TypeId]]]](None) { newSubs =>
                val remaining = available.patch(i, Nil, 1)
                search(pIndex + 1, remaining, newSubs)
              }
            }(Some(_))
          }
        }
      }

      search(0, v2, initialSubstitutions)
    }
  }

  /**
   * Replaces all [[Type.Variable]] instances in `tpe` using the provided substitution map.
   *
   * Specializes parameterized types into concrete proper types for downstream invocation.
   *
   * @param tpe           Pattern type containing variables.
   * @param substitutions Resolved mapping from variables to concrete types.
   * @return Specialized type with all matched variables instantiated.
   */
  def instantiate(tpe: Type[TypeId],
                  substitutions: Map[Type.Variable, ProperType[TypeId]]): ProperType[TypeId] = {
    def go(t: Type[TypeId]): Type[TypeId] = t match {
      case v: Type.Variable =>
        substitutions.get(v).fold[Type[TypeId]](v)(identity)
      case Type.Nominal(name) => Type.Nominal(name)
      case Type.Singleton(sym) => Type.Singleton(sym)
      case Type.Constructor(name, params) => Type.Constructor(name, params)
      case a: Type.Applied[TypeId] =>
        val instantiatedArgs = a.arguments.toVector.foldLeft(Vector.empty[TypeArgument[TypeId]]) { (acc, arg) =>
          acc :+ arg.copy(value = go(arg.value))
        }
        Type.Applied(go(a.constructor), NonEmptyVector.from(instantiatedArgs))
      case u: Type.Union[TypeId] =>
        val instantiatedTypes = u.types.foldLeft(Set.empty[ProperType[TypeId]]) { (acc, elem) =>
          acc + go(elem).asInstanceOf[ProperType[TypeId]]
        }
        Type.Union(SetTwoPlus.from(instantiatedTypes))
      case i: Type.Intersection[TypeId] =>
        val instantiatedTypes = i.types.foldLeft(Set.empty[ProperType[TypeId]]) { (acc, elem) =>
          acc + go(elem).asInstanceOf[ProperType[TypeId]]
        }
        Type.Intersection(SetTwoPlus.from(instantiatedTypes))
      case Type.Function(params, result) =>
        val instantiatedParams = params.foldLeft(Vector.empty[ProperType[TypeId]]) { (acc, p) =>
          acc :+ go(p).asInstanceOf[ProperType[TypeId]]
        }
        Type.Function(instantiatedParams, go(result).asInstanceOf[ProperType[TypeId]])
      case Type.Tuple(elements) =>
        val instantiatedElements = elements.toVector.foldLeft(Vector.empty[ProperType[TypeId]]) { (acc, elem) =>
          acc :+ go(elem).asInstanceOf[ProperType[TypeId]]
        }
        Type.Tuple(VectorTwoPlus.from(instantiatedElements))
      case Type.Unit => Type.Unit
      case Type.Top => Type.Top
      case Type.TopValue => Type.TopValue
      case Type.TopRef => Type.TopRef
      case Type.BottomRef => Type.BottomRef
      case Type.Bottom => Type.Bottom
      case other => other
    }

    go(tpe).asInstanceOf[ProperType[TypeId]]
  }

  /**
   * Extracts all unique [[Type.Variable]] instances occurring within `tpe`.
   */
  def extractVariables(tpe: Type[TypeId]): Set[Type.Variable] = {
    def go(t: Type[TypeId], acc: Set[Type.Variable]): Set[Type.Variable] = t match {
      case v: Type.Variable => acc + v
      case a: Type.Applied[TypeId] =>
        a.arguments.toVector.foldLeft(go(a.constructor, acc)) { (argAcc, arg) =>
          go(arg.value, argAcc)
        }
      case Type.Function(params, result) =>
        val pAcc = params.foldLeft(acc)((curAcc, p) => go(p, curAcc))
        go(result, pAcc)
      case Type.Tuple(elements) =>
        elements.toVector.foldLeft(acc)((curAcc, e) => go(e, curAcc))
      case Type.Union(types) =>
        types.toVector.foldLeft(acc)((curAcc, e) => go(e, curAcc))
      case Type.Intersection(types) =>
        types.toVector.foldLeft(acc)((curAcc, e) => go(e, curAcc))
      case _ => acc
    }

    go(tpe, Set.empty)
  }

  /**
   * Extracts all unique [[Type.Variable]] instances occurring within a native function definition.
   */
  def extractVariables(definition: NativeFunctionDefinition): Set[Type.Variable] = {
    val paramVars = definition.paramGroups.foldLeft(Set.empty[Type.Variable]) { (acc, g) =>
      val fixed = g.params.foldLeft(acc)((pAcc, p) => pAcc ++ extractVariables(p.typ))
      g.variadic.fold(fixed)(v => fixed ++ extractVariables(v.typ))
    }
    paramVars ++ extractVariables(definition.returnType)
  }

  /**
   * Extracts the declared type parameters of a candidate function or method.
   *
   * For instance methods, type variables appearing in the receiver (`this`) parameter
   * are excluded, as they are determined by the receiver type.
   */
  def extractTypeParameters(definition: NativeFunctionDefinition,
                            isMethod: Boolean): Vector[Type.Variable] = {
    val allVars = extractVariables(definition)
    val methodVars = if (isMethod) {
      val receiverVars = definition.paramGroups.headOption
        .flatMap(_.params.headOption)
        .map(p => extractVariables(p.typ))
        .getOrElse(Set.empty)
      allVars -- receiverVars
    } else {
      allVars
    }
    methodVars.toVector.sortBy(_.paramIndex)
  }

  def invertPolarity(v: Variance): Variance = v match {
    case Variance.Covariant => Variance.Contravariant
    case Variance.Contravariant => Variance.Covariant
    case Variance.Invariant => Variance.Invariant
  }

  def combineVariances(v1: Option[Variance], v2: Option[Variance]): Option[Variance] = (v1, v2) match {
    case (None, other) => other
    case (other, None) => other
    case (Some(Variance.Invariant), _) => Some(Variance.Invariant)
    case (_, Some(Variance.Invariant)) => Some(Variance.Invariant)
    case (Some(a), Some(b)) if a == b => Some(a)
    case (Some(_), Some(_)) => Some(Variance.Invariant)
  }

  /**
   * Computes the polarity/variance with which `target` appears inside `tpe`.
   */
  def computeTypeVariance(tpe: Type[TypeId], target: Type.Variable, polarity: Variance): Option[Variance] = tpe match {
    case v: Type.Variable =>
      if (v == target) Some(polarity) else None
    case a: Type.Applied[TypeId] =>
      a.arguments.toVector.foldLeft(Option.empty[Variance]) { (acc, arg) =>
        val argPolarity = arg.parameter.variance match {
          case Variance.Invariant => Variance.Invariant
          case Variance.Covariant => polarity
          case Variance.Contravariant => invertPolarity(polarity)
        }
        val v = computeTypeVariance(arg.value, target, argPolarity)
        combineVariances(acc, v)
      }
    case Type.Function(params, result) =>
      val paramsVar = params.foldLeft(Option.empty[Variance]) { (acc, p) =>
        val pVar = computeTypeVariance(p, target, invertPolarity(polarity))
        combineVariances(acc, pVar)
      }
      val resVar = computeTypeVariance(result, target, polarity)
      combineVariances(paramsVar, resVar)
    case Type.Tuple(elements) =>
      elements.toVector.foldLeft(Option.empty[Variance]) { (acc, elem) =>
        combineVariances(acc, computeTypeVariance(elem, target, polarity))
      }
    case Type.Union(types) =>
      types.toVector.foldLeft(Option.empty[Variance]) { (acc, elem) =>
        combineVariances(acc, computeTypeVariance(elem, target, polarity))
      }
    case Type.Intersection(types) =>
      types.toVector.foldLeft(Option.empty[Variance]) { (acc, elem) =>
        combineVariances(acc, computeTypeVariance(elem, target, polarity))
      }
    case _ => None
  }

  /**
   * Computes the overall variance of `target` within `definition`.
   * Return type is treated as covariant position (+), and parameter types as contravariant positions (-).
   * Unsupplied variadic parameter groups (specified by excludeVariadicGroups) are omitted from parameter variance.
   */
  def computeVariableVariance(definition: NativeFunctionDefinition,
                              target: Type.Variable,
                              excludeVariadicGroups: Set[Int] = Set.empty): Variance = {
    val retVariance = computeTypeVariance(definition.returnType, target, Variance.Covariant)
    val paramVariance = definition.paramGroups.zipWithIndex.foldLeft(Option.empty[Variance]) { case (acc, (g, gIdx)) =>
      val gParamsVar = g.params.foldLeft(acc) { (pAcc, p) =>
        combineVariances(pAcc, computeTypeVariance(p.typ, target, Variance.Contravariant))
      }
      if (excludeVariadicGroups.contains(gIdx)) {
        gParamsVar
      } else {
        g.variadic.fold(gParamsVar) { v =>
          combineVariances(gParamsVar, computeTypeVariance(v.typ, target, Variance.Contravariant))
        }
      }
    }
    combineVariances(retVariance, paramVariance).getOrElse(Variance.Invariant)
  }
}

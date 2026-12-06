package software.kes.scaletta.internal.types

import software.kes.scaletta.api.{ProperType, Type, TypeArgument, TypeId}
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
}

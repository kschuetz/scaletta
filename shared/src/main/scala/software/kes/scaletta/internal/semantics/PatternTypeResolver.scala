package software.kes.scaletta.internal.semantics

import software.kes.scaletta.api.{ProperType, Type, TypeApplier, TypeId}
import software.kes.scaletta.internal.types.{TypeResolutionError, TypeUniverse}

private[semantics] final class PatternTypeResolver(typeUniverse: TypeUniverse) {
  private val hierarchy = typeUniverse.hierarchy

  def productType(typeId: Either[TypeResolutionError, ProperType[TypeId]],
                  targetType: ProperType[TypeId]): Option[ProperType[TypeId]] = typeId match {
    case Right(resolvedType) => Some(resolvedType)
    case Left(TypeResolutionError.NotAProperType(name)) =>
      constructor(name) match {
        case Some(typeConstructor) =>
          val targetArguments = typeArguments(targetType)
          val arguments = if (targetArguments.size == typeConstructor.parameters.size) {
            val inferredType = TypeApplier.fromNode(typeConstructor).applyAll(targetArguments: _*)
            if (hierarchy.isSubtype(inferredType, targetType)) {
              targetArguments
            } else {
              Vector.fill(typeConstructor.parameters.size)(Type.Top: Type[TypeId])
            }
          } else {
            Vector.fill(typeConstructor.parameters.size)(Type.Top: Type[TypeId])
          }
          Some(TypeApplier.fromNode(typeConstructor).applyAll(arguments: _*))
        case None => None
      }
    case Left(_) => None
  }

  def isCompatible(left: ProperType[TypeId],
                   right: ProperType[TypeId]): Boolean =
    if (left == right || left == Type.Top || right == Type.Top) {
      true
    } else if (hierarchy.isSubtype(left, right) || hierarchy.isSubtype(right, left)) {
      true
    } else {
      (left, right) match {
        case (Type.Union(types), _) =>
          types.toVector.foldLeft(false)((matched, t) => matched || isCompatible(t, right))
        case (_, Type.Union(types)) =>
          types.toVector.foldLeft(false)((matched, t) => matched || isCompatible(left, t))
        case _ if isKnownDisjoint(left, right) =>
          false
        case (t1: Type.Tuple[TypeId], t2: Type.Tuple[TypeId]) =>
          if (t1.elements.size == t2.elements.size) {
            t1.elements.toVector.zip(t2.elements.toVector).foldLeft(true) {
              case (compatible, (e1, e2)) => compatible && isCompatible(e1, e2)
            }
          } else {
            false
          }
        case (_: Type.Tuple[TypeId], _) | (_, _: Type.Tuple[TypeId]) =>
          false
        case (Type.Applied(c1, args1), Type.Applied(c2, args2)) if c1 == c2 && args1.size == args2.size =>
          args1.toVector.zip(args2.toVector).foldLeft(true) {
            case (compatible, (a1, a2)) =>
              compatible && isCompatible(a1.value.asInstanceOf[ProperType[TypeId]], a2.value.asInstanceOf[ProperType[TypeId]])
          }
        case (s1: Type.Singleton[TypeId], s2: Type.Singleton[TypeId]) =>
          s1 == s2
        case _ =>
          val glb = hierarchy.greatestLowerBound(left, right)
          glb != Type.Bottom
      }
    }

  private def constructor(name: String): Option[Type.Constructor[TypeId]] = {
    val candidates = typeUniverse.nameIndex.allNames.foldLeft(Vector.empty[Type.Constructor[TypeId]]) {
      (result, fullName) =>
        if (fullName != null && (fullName.name.value == name || fullName.fullName == name)) {
          typeUniverse.nameIndex.get(fullName) match {
            case Some(typeConstructor: Type.Constructor[TypeId]) => result :+ typeConstructor
            case _ => result
          }
        } else {
          result
        }
    }
    candidates match {
      case Vector(typeConstructor) => Some(typeConstructor)
      case _ => None
    }
  }

  private def typeArguments(targetType: ProperType[TypeId]): Vector[Type[TypeId]] = targetType match {
    case Type.Applied(_, arguments) => arguments.toVector.foldLeft(Vector.empty[Type[TypeId]]) {
      (result, argument) => result :+ argument.value
    }
    case _ => Vector.empty
  }

  private def isKnownDisjoint(left: ProperType[TypeId],
                              right: ProperType[TypeId]): Boolean = {
    val leftValue = hierarchy.isSubtype(left, Type.TopValue)
    val rightValue = hierarchy.isSubtype(right, Type.TopValue)
    val leftRef = hierarchy.isSubtype(left, Type.TopRef)
    val rightRef = hierarchy.isSubtype(right, Type.TopRef)

    (leftValue && rightRef) ||
      (leftRef && rightValue) ||
      (leftValue && rightValue && left != Type.TopValue && right != Type.TopValue)
  }
}

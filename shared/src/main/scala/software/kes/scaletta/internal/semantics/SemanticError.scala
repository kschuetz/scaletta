package software.kes.scaletta.internal.semantics

import software.kes.scaletta.api.{ProperType, TypeId}
import software.kes.scaletta.internal.types.TypeResolutionError

sealed trait SemanticError

object SemanticError {
  // Scoping and declaration errors
  final case class ForwardReference(name: String) extends SemanticError

  final case class RecursiveReference(name: String) extends SemanticError

  final case class UnknownIdentifier(name: String) extends SemanticError

  final case class DuplicateDefinition(name: String) extends SemanticError

  // Type compatibility errors
  final case class TypeMismatch(expected: ProperType[TypeId],
                                actual: ProperType[TypeId]) extends SemanticError

  final case class ConditionNotBoolean(actual: ProperType[TypeId]) extends SemanticError

  final case class UnboundExpressionNotUnit(actual: ProperType[TypeId]) extends SemanticError

  // Method, function, and field resolution errors
  final case class NoSuchMethod(receiverType: ProperType[TypeId],
                                name: String,
                                argTypes: Vector[ProperType[TypeId]]) extends SemanticError

  final case class NoSuchFunction(name: String,
                                  argTypes: Vector[ProperType[TypeId]]) extends SemanticError

  final case class AmbiguousCall(name: String,
                                 candidateCount: Int) extends SemanticError

  final case class NoSuchField(receiverType: ProperType[TypeId],
                               name: String) extends SemanticError

  final case class NotCallable(targetType: ProperType[TypeId]) extends SemanticError

  final case class NoSuchInterpolator(name: String) extends SemanticError

  // Named and default argument errors
  final case class PositionalAfterNamed() extends SemanticError

  final case class UnknownParameterName(paramName: String,
                                        targetName: String) extends SemanticError

  final case class DuplicateArgument(paramName: String) extends SemanticError

  final case class MissingArgument(paramName: String,
                                   targetName: String) extends SemanticError

  final case class TooManyArguments(targetName: String,
                                    expectedCount: Int,
                                    actualCount: Int) extends SemanticError

  // Lambda and function errors
  final case class LambdaArityMismatch(expectedArity: Int,
                                       actualArity: Int) extends SemanticError

  // Pattern and declaration constraints
  final case class RefutableValPattern(description: String) extends SemanticError

  final case class InexhaustiveMatch(description: String) extends SemanticError

  final case class UnreachableCase() extends SemanticError

  // Runtime context errors
  final case class UnsatisfiedContextRequirement(contextType: TypeId) extends SemanticError

  // Polymorphic resolution errors
  final case class TypeArgumentArityMismatch(expectedCount: Int,
                                             actualCount: Int) extends SemanticError

  final case class UnresolvedTypeParameter(variable: ProperType[TypeId]) extends SemanticError

  final case class SplatNonCollection(actual: ProperType[TypeId]) extends SemanticError

  // Type resolution errors
  final case class TypeResolution(error: TypeResolutionError) extends SemanticError
}

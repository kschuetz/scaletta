package software.kes.scaletta.internal.semantics

import software.kes.scaletta.api.{ProperType, TypeId}

/** Unifies Linker slot identity with TypeChecker attribution so later passes can share one binding record. */
final case class UnifiedScopeBinding(name: String,
                                     slot: Int,
                                     kind: LocalBindingKind,
                                     tpe: Option[ProperType[TypeId]],
                                     signature: Option[CallSignature] = None,
                                     errorOpt: Option[SemanticError] = None)

package software.kes.scaletta.internal.semantics

import software.kes.scaletta.api.{ProperType, TypeId}
import software.kes.scaletta.internal.ast.{Attributed, TypedPhase}

final case class CallFormal(name: String,
                            tpe: ProperType[TypeId],
                            callByName: Boolean,
                            default: Option[Attributed[TypedPhase.Expression[Attributed]]])

final case class CallParamGroup(parameters: Vector[CallFormal],
                                variadic: Option[CallFormal])

final case class CallSignature(groups: Vector[CallParamGroup])

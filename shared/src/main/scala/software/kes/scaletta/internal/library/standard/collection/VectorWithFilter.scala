package software.kes.scaletta.internal.library.standard.collection

import software.kes.scaletta.api.Callback

case class VectorWithFilter(underlying: Vector[Any],
                            predicates: Vector[Callback])

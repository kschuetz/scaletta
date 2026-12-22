package software.kes.scaletta.api

object VariadicParameter {
  def byName(name: Name, typ: ProperType[TypeId]): VariadicParameter =
    VariadicParameter(name, typ, callByName = true)
}

case class VariadicParameter(name: Name,
                             typ: ProperType[TypeId],
                             callByName: Boolean = false) {
  def byName: VariadicParameter =
    copy(callByName = true)
}

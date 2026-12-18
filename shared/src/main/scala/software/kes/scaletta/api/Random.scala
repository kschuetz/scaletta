package software.kes.scaletta.api

trait Random {
  def nextBoolean(): Boolean

  def nextDouble(): Double

  def between(minInclusive: Double, maxExclusive: Double): Double

  def nextFloat(): Float

  def between(minInclusive: Float, maxExclusive: Float): Float

  def nextInt(): Int

  def nextInt(n: Int): Int

  def between(minInclusive: Int, maxExclusive: Int): Int

  def nextLong(): Long

  def nextLong(n: Long): Long

  def between(minInclusive: Long, maxExclusive: Long): Long

  def nextString(length: Int): String

  def nextPrintableChar(): Char
}

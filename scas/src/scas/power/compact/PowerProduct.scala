package scas.power.compact

import scas.variable.Variable

trait PowerProduct extends scas.power.convertable.ArrayPowerProduct[Int] {
  def shift: Int
  def newInstance(variables: Variable*) = newInstance(shift, variables*)
  def newInstance(shift: Int, variables: Variable*): PowerProduct
  val mask = (1 << (1 << shift)) - 1
  inline def drift(n: Int) = n + n / ((1 << (5 - shift)) - 1)
  override def length = (drift(nbvars - 1) >> (5 - shift)) + 1
  override def multiply(x: Array[Int], y: Array[Int], z: Array[Int]) = {
    var i = 0
    while i < length do {
      z(i) = x(i) + y(i)
      i += 1
    }
    z
  }
  override def divide(x: Array[Int], y: Array[Int], z: Array[Int]) = {
    for i <- 0 until length do {
      assert (x(i) >= y(i))
      z(i) = x(i) - y(i)
    }
    z
  }
  extension (x: Array[Int]) {
    override def get(i: Int) = {
      val p = drift(i) << shift
      val q = p >> 5
      val r = p & 31
      (x(q) >> r) & mask
    }
    override def set(i: Int, c: Int) = {
      val p = drift(i) << shift
      val q = p >> 5
      val r = p & 31
      x(q) |= (c & mask) << r
    }
  }
}

package scife.util

object Math {

  def cantorInverse(z: Int) = {
    val t: Int = math.floor( (-1d + math.sqrt(1d + 8 * z))/ 2d ).toInt
    val y = z - t * (t + 1) / 2
    val x = t - y
    assert(t * (t + 3) / 2 - z == x)
//    fine("For z=%d, we got reverse (%d, %d)".format(z, x, y))
    (x, y)
  }

  val lnOf2 = scala.math.log(2) // natural log of 2
  def log2(x: Double): Double = scala.math.log(x) / lnOf2

  object Binomial {
    def main(args: Array[String]): Unit = {
      val n = 5
      val k = 3
      val result = binomialCoefficient(n, k)
      println("The Binomial Coefficient of %d and %d equals %d.".format(n, k, result))
    }

    def binomialCoefficient(n: Int, k: Int): Int =
      ( (BigInt(n - k + 1) to n).product /
      (BigInt(1) to k).product).intValue
  }

  object Catalan {
    def factorial(n: BigInt) = BigInt(1).to(n).foldLeft(BigInt(1))(_ * _)

    def catalan(n: BigInt) = factorial(2 * n) / (factorial(n + 1) * factorial(n))
  }
  
}

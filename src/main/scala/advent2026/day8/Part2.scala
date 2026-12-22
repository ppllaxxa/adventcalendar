package advent2026.day8

object Part2 {

  var str = "bdmwrvhq"
  val start = 1514
  val length = 16
  val extra = 100000000000000L
  val number1 = 99999998250180L + str.length

  def main(args: Array[String]): Unit = {
    var iter = 1
    while (iter != 7522) {
      val add = str.substring(iter - 1, 2 * iter - 1).reverse
      str = str + add
      iter += 1
    }

    println(str.length)
    val add = str.substring(14142136 - 1, 2 * 14142136 - 1).reverse
    val passStart = (extra + start - number1).intValue
    println(add.substring(passStart - 1, passStart - 1 + length))
  }
  //rdmrwmhvrwbqhvrd

  //14142135 => 99999998250180 + 5 = 99999998250185
  //14142136 => 100000012392316 + 5 = 100000012392321
  //100000000000060 - 99999998250185 = 1749875 symbol in 14142136 inverted string - pass start*/

}

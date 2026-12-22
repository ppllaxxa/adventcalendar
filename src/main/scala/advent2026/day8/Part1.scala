package advent2026.day8

object Part1 {

  var str = "abcde"
  val start = 60
  val length = 8

  def main(args: Array[String]): Unit = {
    var iter = 1
    while (str.length < start + length) {
      val add = str.substring(iter-1, 2*iter-1).reverse
      println(s"iter: $iter")
      println(s"add: $add")
      str = str + add
      println(s"str (${str.length}): $str")
      iter += 1
    }
    println(iter)
    println(str)
    println(str.substring(start-1, start-1+length))

    println((1 to 100).sum)
  }
}

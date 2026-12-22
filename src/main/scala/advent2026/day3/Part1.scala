package advent2026.day3

object Part1 {

  def main(args: Array[String]): Unit = {
    val source = scala.io.Source.fromFile(this.getClass.getResource("input.txt").toURI)
    val map = try source.getLines().map(l => {
      l.map(c => if (c == '#') 1 else 0).toArray
    }).toArray finally source.close()
    var squares = 0
    for (i <- 0 until map.length - 1) {
      for (j <- 0 until map(i).length - 1) {
        val point = map(i)(j)
        if (point == 1) {
          squares += countSquares(map, i, j)
        }
      }
    }
    println(squares)
  }

  private def countSquares(map: Array[Array[Int]], i: Int, j: Int): Int = {
    var squares = 0
    for (k <- (j + 1) until map(i).length) {
      val rightTop = (i, k)
      val point = map(rightTop._1)(rightTop._2)
      if (point == 1 && (i + k - j <= map.length - 1) && map(i + k - j)(j) == 1 && map(i + k - j)(k) == 1) {
        squares += 1
      }
    }
    squares
  }
}

package advent2026.day4

object Part2 {

  def main(args: Array[String]): Unit = {
    val source = scala.io.Source.fromFile(this.getClass.getResource("input.txt").toURI)
    val lines = try source.getLines().toList finally source.close()
    println(shortest(lines.mkString))
  }

  private def shortest(line: String): Int = {
    (1 to line.length).find(size => valid(line, size)).get
  }

  private def valid(line: String, size: Int): Boolean = {
    line.indices.groupBy(_ % size).values.forall(ids => ids.map(line(_)).filter(_ != '?').distinct.size <= 1)
  }
}

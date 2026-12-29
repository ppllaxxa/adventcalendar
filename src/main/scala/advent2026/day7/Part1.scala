package advent2026.day7

import scala.collection.mutable
import scala.util.matching.Regex

object Part1 {

  def main(args: Array[String]): Unit = {
    val lights: mutable.Map[Int, List[Int]] = mutable.Map()
    val source = scala.io.Source.fromFile(this.getClass.getResource("input.txt").toURI)

    val points: Map[String, List[Location]] = try source.getLines().map(l => {
      parseClue(l)
    }).filter(_.isDefined).map(_.get).toList.groupBy(_.id) finally source.close()

    println(points.size)
    println(points("SHOVEL").head.coordinates(points))
  }

  // 1. Абсолютные координаты: "A is at 10606,13707"
  val AtPattern: Regex =
    """^([A-Z0-9_]+)\s+is\s+at\s+(-?\d+)\s*,\s*(-?\d+)$""".r

  // 2. Относительное смещение: "B is +17,-161 from A"
  val OffsetPattern: Regex =
    """^([A-Z0-9_]+)\s+is\s+([+-]?\d+)\s*,\s*([+-]?\d+)\s+from\s+([A-Z0-9_]+)$""".r

  // 3. Точка между двумя другими: "SHOVEL is between F and C"
  val BetweenPattern: Regex =
    """^([A-Z0-9_]+)\s+is\s+between\s+([A-Z0-9_]+)\s+and\s+([A-Z0-9_]+)$""".r

  sealed trait Location {
    val id: String
    def coordinates(points: Map[String, List[Location]]): (Int, Int) = this match {
      case At(id, x, y) => (x, y)
      case Offset(id, dx, dy, from) =>
//        println(this)
        val (x: Int, y: Int) = points(from).head.coordinates(points)
        val (x1, y1) = (x + dx, y + dy)
//        println(s"After Offset: $x1, $y1")
        (x1, y1)
      case Between(id, first, second) =>
//        println(this)
        val (x1, y1) = points(first).head.coordinates(points)
        val (x2, y2) = points(second).head.coordinates(points)
//        println(s"First $x1, $y1, Second $x2, $y2")
        val (x, y) = ((x1 + x2) / 2, (y1 + y2) / 2)
//        println(s"After Between: $x1, $y1")
        (x, y)
    }
  }
  final case class At(override val id: String, x: Int, y: Int) extends Location

  final case class Offset(override val id: String, dx: Int, dy: Int, from: String) extends Location

  final case class Between(override val id: String, first: String, second: String) extends Location

  def parseClue(line: String): Option[Location] = line.trim match {
    case AtPattern(p, x, y) =>
      Some(At(p, x.toInt, y.toInt))
    case OffsetPattern(p, dx, dy, from) =>
      Some(Offset(p, dx.toInt, dy.toInt, from))
    case BetweenPattern(p, a, b) =>
      Some(Between(p, a, b))
    case _ =>
//      println(line)
      None
  }
}
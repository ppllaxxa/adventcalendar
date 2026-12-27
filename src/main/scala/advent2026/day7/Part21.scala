package advent2026.day7

import advent2026.day7.Part2.{Location, parseClue}

import scala.collection.mutable

object Part21 {

  import scala.util.matching.Regex
  import scala.annotation.tailrec

  sealed trait Clue {
    def point: String
  }

  final case class At(point: String, x: Int, y: Int) extends Clue

  final case class Offset(point: String, dx: Int, dy: Int, from: String) extends Clue

  final case class Between(point: String, first: String, second: String) extends Clue

  case class Point(x: Double, y: Double)

  val AtPattern: Regex = """^([A-Z0-9_]+)\s+is\s+at\s+(-?\d+)\s*,\s*(-?\d+)$""".r
  val OffsetPattern: Regex = """^([A-Z0-9_]+)\s+is\s+([+-]?\d+)\s*,\s*([+-]?\d+)\s+from\s+([A-Z0-9_]+)$""".r
  val BetweenPattern: Regex = """^([A-Z0-9_]+)\s+is\s+between\s+([A-Z0-9_]+)\s+and\s+([A-Z0-9_]+)$""".r

  def parseClue(line: String): Option[Clue] = line.trim match {
    case AtPattern(p, x, y) => Some(At(p, x.toInt, y.toInt))
    case OffsetPattern(p, dx, dy, fr) => Some(Offset(p, dx.toInt, dy.toInt, fr))
    case BetweenPattern(p, a, b) => Some(Between(p, a, b))
    case _ => None
  }

  def tryEval(clue: Clue, known: Map[String, Point]): Option[Point] = clue match {
    case At(_, x, y) =>
      Some(Point(x, y))
    case Offset(_, dx, dy, from) =>
      known.get(from).map(p => Point(p.x + dx, p.y + dy))
    case Between(_, a, b) =>
      for {
        pa <- known.get(a)
        pb <- known.get(b)
      } yield Point((pa.x + pb.x) / 2.0, (pa.y + pb.y) / 2.0)
  }

  @tailrec
  private def solve(clues: List[Clue], known: Map[String, Point] = Map.empty): Map[String, Point] = {
    val newlyResolved = clues.view
      .filterNot(c => known.contains(c.point))
      .flatMap(c => tryEval(c, known).map(p => c.point -> p))
      .toMap

    if (newlyResolved.isEmpty) known
    else solve(clues, known ++ newlyResolved)
  }

  def main(args: Array[String]): Unit = {
    val lights: mutable.Map[Int, List[Int]] = mutable.Map()
    val source = scala.io.Source.fromFile(this.getClass.getResource("input.txt").toURI)

    val points = try source.getLines().map(l => {
      parseClue(l)
    }).filter(_.isDefined).map(_.get).toList finally source.close()

    val res = solve(points)

    println(res)
//    res.map(_._2).foreach(println)
  }
}

package advent2026.day6

import scala.collection.mutable

object Part1 {

  def main(args: Array[String]): Unit = {
    val lights: mutable.Map[Int, List[Int]] = mutable.Map()
    val source = scala.io.Source.fromFile(this.getClass.getResource("input.txt").toURI)

    try source.getLines().foreach(l => {
      val lightId = l.split("-").toArray(0).toInt
      val neighbors = l.split("-").toArray(1).split(",").map(_.toInt).toList
      lights.put(lightId, neighbors ::: lights.getOrElse(lightId, List()))
      neighbors.map(neighbor => {
        lights.put(neighbor, lightId :: lights.getOrElse(neighbor, List()))
      })
    }) finally source.close()

    val max = lights.size
    println(lights)
    val width = Math.sqrt(max).intValue
    val mid = (width.doubleValue / 2).round.intValue

    val corner: (Int, List[Int]) = lights.find(_._2.size == 2).get
    val borders = lights.filter(_._2.size <= 3)
    println(s"corner: $corner")
    val halfEdge = buildHalfLine(corner, borders, List(), mid, edge = true)
    println(s"halfEdge $halfEdge")

    var prevHalfLine = halfEdge
    var first = lights.find(_._1 == lights(prevHalfLine.last).filter(!prevHalfLine.contains(_)).head).get
    for (i <- 2 to mid) {
      println(s"first: $first")
      val newHalfLine = buildHalfLine(first, lights, prevHalfLine, mid, edge = false)
      first = lights.find(_._1 == lights(newHalfLine.last).filter(l => !prevHalfLine.contains(l) && !newHalfLine.contains(l)).head).get
      prevHalfLine = newHalfLine
    }
    println(prevHalfLine.head)
  }

  private def buildHalfLine(first: (Int, List[Int]), lights: mutable.Map[Int, List[Int]], prevHalfLine: List[Int], mid: Int, edge: Boolean) = {
    var halfLine = List(first._1)
    var next = first._1
    while (halfLine.size != mid) {
      val light =
        try {
          println(s"cands before filter: ${lights(next)}")
          val t = lights(next).filter(n => {
            !halfLine.contains(n) && !prevHalfLine.contains(n) && ((!edge && lights(n).size == 4 && lights(n).exists(prevHalfLine.contains)) || (edge && lights.contains(n)))
          })
          println(s"cands after filter: $t")
          t.head
        } catch {
          case ex =>
            println("asd")
            throw ex
        }
      next = light
      halfLine = next +: halfLine
      println(s"halfLine: $halfLine")
    }
    halfLine
  }
}
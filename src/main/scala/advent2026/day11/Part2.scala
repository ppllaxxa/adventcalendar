package advent2026.day11

import scala.util.matching.Regex

object Part2 {

  def main(args: Array[String]): Unit = {
    val start = System.currentTimeMillis()
    val source = scala.io.Source.fromFile(this.getClass.getResource("input.txt").toURI)

    val instructions: List[Instruction] = try source.getLines().map(l => {
      parse(l)
    }).filter(_.isDefined).map(_.get).toList.reverse finally source.close()

    var nextIter: List[Interval] = List(Interval(Some(2026L), Some(2026L)))
    var opers = instructions
    while (opers.nonEmpty) {
      val intervals = nextIter.flatMap(interval => {
        opers.head.unApply(interval)
      })
      opers = opers.tail
      nextIter = intervals.sortBy(_.left).foldLeft(List.empty[Interval]) {
        case (Nil, next) => List(next)
        case (acc @ prev :: rest, next) =>
          val canMerge = (prev.right, next.left) match {
            case (Some(right), Some(left)) => left <= right + 1
          }

          if (canMerge) Interval(minLeft(prev.left, next.left), maxRight(prev.right, next.right)) :: rest
          else next :: acc
      }
    }
    println(nextIter.map(_.length).sum)
    println(System.currentTimeMillis() - start)
  }

  val accPlus: Regex =
    """^acc = acc \+ (-?\d+)(?: if acc ([<>]) (-?\d+))?$""".r

  val minusAcc: Regex =
    """^acc = (-?\d+) - acc(?: if acc ([<>]) (-?\d+))?$""".r

  sealed trait Instruction(condTrue: Interval, condFalse: Interval) {

    def unApply(acc: Interval): List[Interval] = {
      val prevAcc = unCalc(acc)
      if (condTrue.isEmpty)
        List(prevAcc)
      else {
        val trueInterval = condTrue.intersect(prevAcc)
        val falseInterval = condFalse.intersect(acc)
        List(trueInterval, falseInterval).filter(i => !i.isEmpty && i.isGood)
      }
    }

    def unCalc(acc: Interval): Interval
  }

  case class Interval(left: Option[Long], right: Option[Long]) {
    def isEmpty: Boolean = left.isEmpty && right.isEmpty
    def intersect(other: Interval): Interval = Interval(maxLeft(left, other.left), minRight(right, other.right))
    def length: Long = (left, right) match {
      case (Some(l), Some(r)) if l <= r => r - l + 1
      case _                            => 0L
    }

    def isGood: Boolean = (left, right) match {
      case (Some(l), Some(r)) if l <= r => true
      case _ => false
    }
  }

  final case class AccPlus(appender: Long, condTrue: Interval, condFalse: Interval) extends Instruction(condTrue, condFalse) {
    override def unCalc(acc: Interval): Interval = Interval(acc.left.map(_ - appender), acc.right.map(_ - appender))
  }

  final case class MinusAcc(minuend: Long, condTrue: Interval, condFalse: Interval) extends Instruction(condTrue, condFalse) {
    override def unCalc(acc: Interval): Interval = Interval(acc.right.map(minuend - _), acc.left.map(minuend - _))
  }

  def parse(line: String): Option[Instruction] = line match {
    case accPlus(appender, oper, digit) =>
      val (condTrue, condFalse) = getCondition(oper, digit)
      Some(AccPlus(appender.toLong, condTrue, condFalse))
    case minusAcc(minuend, oper, digit) =>
      val (condTrue, condFalse) = getCondition(oper, digit)
      Some(MinusAcc(minuend.toLong, condTrue, condFalse))
  }

  private def getCondition(oper: String | Null, digit: String | Null): (Interval, Interval) = {
    val condition = oper match {
      case ">" => (Interval(Some(digit.toLong + 1), None), Interval(None, Some(digit.toLong)))
      case "<" => (Interval(None, Some(digit.toLong - 1)), Interval(Some(digit.toLong), None))
      case _ => (Interval(None, None), Interval(None, None))
    }
    condition
  }

  def maxLeft(a: Option[Long], b: Option[Long]): Option[Long] = (a, b) match {
    case (Some(left1), Some(left2)) => Some(left1.max(left2))
    case (Some(left1), None) => Some(left1)
    case (None, Some(left2)) => Some(left2)
  }

  def minRight(a: Option[Long], b: Option[Long]): Option[Long] = (a, b) match {
    case (Some(right1), Some(right2)) => Some(right1.min(right2))
    case (Some(right1), None) => Some(right1)
    case (None, Some(right2)) => Some(right2)
  }

  def minLeft(a: Option[Long], b: Option[Long]): Option[Long] = (a, b) match {
    case (None, _) | (_, None) => None
    case (Some(left1), Some(left2)) => Some(left1.min(left2))
  }

  def maxRight(a: Option[Long], b: Option[Long]): Option[Long] = (a, b) match {
    case (None, _) | (_, None) => None
    case (Some(right1), Some(right2)) => Some(right1.max(right2))
  }
}
package advent2026.day11

import scala.collection.mutable
import scala.util.matching.Regex

object Part1 {

  def main(args: Array[String]): Unit = {
    val lights: mutable.Map[Int, List[Int]] = mutable.Map()
    val source = scala.io.Source.fromFile(this.getClass.getResource("input.txt").toURI)

    val instructions: List[Instruction] = try source.getLines().map(l => {
      parse(l)
    }).filter(_.isDefined).map(_.get).toList finally source.close()

    println(instructions.foldLeft(417L)((acc, instruction) => {
      instruction.apply(acc)
    }))
  }

  val accPlus: Regex =
    """^acc = acc \+ (-?\d+)(?: if acc ([<>]) (-?\d+))?$""".r

  val minusAcc: Regex =
    """^acc = (-?\d+) - acc(?: if acc ([<>]) (-?\d+))?$""".r

  sealed trait Instruction(condition: Option[Long => Boolean]) {
    def apply(acc: Long): Long =
      if (condition.forall(_(acc))) calc(acc) else acc

    def calc(acc: Long): Long
  }
  final case class AccPlus(appender: Long, condition: Option[Long => Boolean]) extends Instruction(condition) {
    override def calc(acc: Long): Long = acc + appender
  }

  final case class MinusAcc(minuend: Long, condition: Option[Long => Boolean]) extends Instruction(condition) {
    override def calc(acc: Long): Long = minuend - acc
  }

  def parse(line: String): Option[Instruction] = line match {
    case accPlus(appender, oper, digit) =>
      val condition = getCondition(oper, digit)
      Some(AccPlus(appender.toLong, condition))
    case minusAcc(minuend, oper, digit) =>
      val condition = getCondition(oper, digit)
      Some(MinusAcc(minuend.toLong, condition))
  }

  private def getCondition(oper: String | Null, digit: String | Null): Option[Long => Boolean] = {
    val condition: Option[Long => Boolean] = oper match {
      case ">" => Some(_ > digit.toLong)
      case "<" => Some(_ < digit.toLong)
      case _ => None
    }
    condition
  }
}
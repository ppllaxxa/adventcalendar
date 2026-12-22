package advent2026.day5

import scala.collection.mutable

object Part2 {

  val input = "[9] [bksp] [*9] [/2] [*5] [oct] [1->9] [0->2] [3]"

  def main(args: Array[String]): Unit = {
    val opers = input.split(" ").map(parse).toList
    println(opers)
    println(findAll(opers, opers.filter(_.isFirst)).sum)
  }

  def findAll(
                        opers: List[Oper],
                        firstOpers: List[Oper],
                        maxLen: Int = 4
                      ): mutable.Set[Int] = {
    val visited = mutable.Set[Int]()
    val queue = mutable.Queue[String]()

    for (op <- firstOpers) {
      val next = op.process("0")
      val value = next.toInt
      if (visited.add(value)) queue.enqueue(next)
    }

    while (queue.nonEmpty) {
      val current = queue.dequeue()
      for (op <- opers) {
        val next = op.process(current)
        if (next.length <= maxLen) {
          val value = next.toInt
          if (visited.add(value)) queue.enqueue(next)
        }
      }
    }

    visited
  }

  private val append = """\[(\d+)\]""".r
  private val multiply = """\[\*(\d+)\]""".r
  private val divide = """\[/(\d+)\]""".r
  private val replace = """\[(\d+)->(\d+)\]""".r
  private val octal = """\[oct\]""".r
  private val remove = """\[bksp\]""".r

  def parse(oper: String): Oper = oper match {
    case append(n) => Append(n.toInt)
    case multiply(n) => Multiply(n.toInt)
    case divide(n) => Divide(n.toInt)
    case replace(from, to) => Replace(from, to)
    case octal() => Octal()
    case remove() => Remove()
  }

  trait Oper {
    def process(source: String): String

    def isFirst: Boolean = false
  }

  case class Append(number: Int) extends Oper {
    def process(source: String): String = source match {
      case "0" => number.toString
      case str => str + number.toString
    }

    override def isFirst: Boolean = true
  }

  case class Multiply(number: Int) extends Oper {
    def process(source: String): String = (source.toInt * number).toString
  }

  case class Divide(number: Int) extends Oper {
    def process(source: String): String = (source.toInt / number).toString
  }

  case class Replace(from: String, to: String) extends Oper {
    def process(source: String): String = source.replaceAll(from, to)

    override def isFirst: Boolean = true
  }

  case class Octal() extends Oper {
    def process(source: String): String = source.toInt.toOctalString
  }

  case class Remove() extends Oper {
    def process(source: String): String = source match {
      case "0" => "0"
      case str if str.length == 1 => "0"
      case str => str.dropRight(1)
    }
  }
}
package advent2026.day5

object Part1 {

  val input = "[9] [*9] [/2] [1->9] [oct] [bksp]"

  def main(args: Array[String]): Unit = {
    val opers = input.split(" ").map(parse).toList
    println(opers)
    val combs = generate(opers, opers.filter(_.isFirst))
    println(combs.size)
    println(
      combs.map {
        btns =>
          val result = btns.foldLeft("0") {
            case (acc, op) => op.process(acc)
          }.toInt
          println(s"buttons: $btns, result: $result")
          result
      }.toSet.sum
    )
  }

  def generate(
                digits: List[Oper],
                firstDigits: List[Oper]
              ): List[List[Oper]] = {
    def build(current: List[Oper]): List[List[Oper]] = {
      if (current.length == 3) Nil
      else {
        val nextCandidates = if (current.isEmpty) firstDigits else digits

        nextCandidates.flatMap { d =>
          val next = current :+ d
          next :: build(next)
        }
      }
    }

    build(Nil)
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
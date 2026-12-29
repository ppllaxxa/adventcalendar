package advent2026.day7

import scala.util.matching.Regex
import scala.collection.mutable

object Part23 {
  def main(args: Array[String]): Unit = {
    val source = scala.io.Source.fromFile(this.getClass.getResource("input.txt").toURI)

    val input = try source.getLines().toSeq finally source.close()

    val (eqX, eqY) = SystemSolver.parse(input)
    val solvedX = SystemSolver.solve(eqX)
//    val solvedY = SystemSolver.solve(eqY)

    println("X for X: " + solvedX.get("RHTC").map(_.format).getOrElse("free"))
//    println("Y for X: " + solvedY.get("WFFG").map(_.format).getOrElse("free"))
//    println("GCJDCK == FCBHJS check -> " + solvedY.get("GCJDCK").map(_.format).getOrElse("free"))
  }

  final case class Rational(num: BigInt, den: BigInt = 1) {
    require(den != 0, "Denominator cannot be zero")

    private val (n, d) = {
      val g = num.gcd(den)
      val sign = if (den < 0) -1 else 1
      (sign * (num / g), sign * (den / g))
    }

    def +(that: Rational): Rational = Rational(n * that.d + that.n * d, d * that.d)

    def -(that: Rational): Rational = Rational(n * that.d - that.n * d, d * that.d)

    def *(that: Rational): Rational = Rational(n * that.n, d * that.d)

    def /(that: Rational): Rational = Rational(n * that.d, d * that.n)

    def unary_- : Rational = Rational(-n, d)

    def isZero: Boolean = n == 0

    override def toString: String =
      if (d == 1) n.toString else s"$n/$d"
  }

  object Rational {
    val Zero: Rational = Rational(0)

    def of(v: Long): Rational = Rational(v, 1)
  }

  final case class LinearExpr(
                               terms: Map[String, Rational] = Map.empty,
                               const: Rational = Rational.Zero
                             ) {
    def format: String = {
      val parts = scala.collection.mutable.ListBuffer.empty[String]
      terms.toSeq.sortBy(_._1).foreach { case (name, coeff) =>
        val sign = if (coeff.num < 0) "-" else if (parts.nonEmpty) "+" else ""
        val absCoeff = if (coeff.num < 0) -coeff else coeff
        val coeffStr =
          if (absCoeff == Rational.of(1)) ""
          else s"$absCoeff*"
        parts += s"$sign$coeffStr$name"
      }
      if (!const.isZero || parts.isEmpty) {
        val sign = if (const.num < 0) "-" else if (parts.nonEmpty) "+" else ""
        val absConst = if (const.num < 0) -const else const
        parts += s"$sign$absConst"
      }
      parts.mkString(" ")
    }
  }

  object LinearExpr {
    val Zero: LinearExpr = LinearExpr()

    def varRef(name: String): LinearExpr = LinearExpr(Map(name -> Rational.of(1)))
  }

  // Линейное уравнение вида: sum(coeff_i * var_i) = rhs
  final case class Equation(coeffs: Map[String, Rational], rhs: Rational) {
    def isZero: Boolean = coeffs.isEmpty && rhs.isZero
  }

  object SystemSolver {
    private val AtRx: Regex = """^\s*(\S+)\s+is\s+at\s+(-?\d+)\s*,\s*(-?\d+)\s*$""".r
    private val OffsetRx: Regex = """^\s*(\S+)\s+is\s+([+-]?\d+)\s*,\s*([+-]?\d+)\s+from\s+(\S+)\s*$""".r
    private val BetweenRx: Regex = """^\s*(\S+)\s+is\s+between\s+(\S+)\s+and\s+(\S+)\s*$""".r

    private def addCoeff(m: Map[String, Rational], name: String, delta: Rational): Map[String, Rational] = {
      val next = m.getOrElse(name, Rational.Zero) + delta
      if (next.isZero) m - name else m.updated(name, next)
    }

    def parse(lines: Seq[String]): (Vector[Equation], Vector[Equation]) = {
      val eqX = Vector.newBuilder[Equation]
      val eqY = Vector.newBuilder[Equation]

      lines.map(_.trim).filter(_.nonEmpty).foreach {
        case AtRx(name, x, y) =>
          eqX += Equation(Map(name -> Rational.of(1)), Rational.of(x.toLong))
          eqY += Equation(Map(name -> Rational.of(1)), Rational.of(y.toLong))

        case OffsetRx(name, dx, dy, from) =>
          // name - from = dx
          val c = addCoeff(Map(name -> Rational.of(1)), from, Rational.of(-1))
          eqX += Equation(c, Rational.of(dx.toLong))
          eqY += Equation(c, Rational.of(dy.toLong))

        case BetweenRx(name, a, b) =>
          // 2*name - a - b = 0
          var c = Map(name -> Rational.of(2))
          c = addCoeff(c, a, Rational.of(-1))
          c = addCoeff(c, b, Rational.of(-1))
          eqX += Equation(c, Rational.Zero)
          eqY += Equation(c, Rational.Zero)

        case other =>
          throw new IllegalArgumentException(s"Cannot parse: $other")
      }

      (eqX.result(), eqY.result())
    }

    /**
     * Разреженный метод Гаусса-Жордана:
     * возвращает Map[переменная -> (выражение_через_свободные_переменные, константа)]
     * и отдельно значения всех однозначно найденных переменных.
     */
    def solve(equations: Vector[Equation]): Map[String, LinearExpr] = {
      val vars = equations.flatMap(_.coeffs.keys).distinct.sorted
      val rows = mutable.ArrayBuffer.from(equations)
      val pivotVars = mutable.ArrayBuffer.empty[(String, Int)]

      var pivotRow = 0
      for (v <- vars if pivotRow < rows.length) {
        val idx = rows.indexWhere(_.coeffs.contains(v), pivotRow)
        println(v)
        println(pivotRow)
        if (idx != -1) {
          println(s"rows before: $rows")
          val tmp = rows(pivotRow)
          rows(pivotRow) = rows(idx)
          rows(idx) = tmp

          val pivotEq = rows(pivotRow)
          val pivotCoeff = pivotEq.coeffs(v)

          // Нормализуем строку, чтобы коэффициент при v стал 1
          val normCoeffs = pivotEq.coeffs.view.mapValues(_ / pivotCoeff).toMap
          val normRhs = pivotEq.rhs / pivotCoeff
          rows(pivotRow) = Equation(normCoeffs, normRhs)

          // Обнуляем переменную v во всех остальных строках
          for (r <- rows.indices if r != pivotRow) {
            val row = rows(r)
            row.coeffs.get(v).foreach { factor =>
              val updatedCoeffs = normCoeffs.foldLeft(row.coeffs) { case (acc, (k, c)) =>
                addCoeff(acc, k, -(factor * c))
              }
              val updatedRhs = row.rhs - factor * normRhs
              rows(r) = Equation(updatedCoeffs, updatedRhs)
            }
          }

          println(s"rows after: $rows")
          pivotVars += (v -> pivotRow)
          pivotRow += 1
        }
      }

      // Проверка на противоречие (0 = nonZero)
      rows.foreach { r =>
        if (r.coeffs.isEmpty && !r.rhs.isZero)
          throw new IllegalStateException(s"Inconsistent system: 0 = ${r.rhs}")
      }

      // Из каждой ведущей строки получаем: v = rhs - sum(остальных членов)
      pivotVars.map { case (v, r) =>
        val row = rows(r)
        val restTerms = (row.coeffs - v).view.mapValues(-_).toMap
        v -> LinearExpr(restTerms, row.rhs)
      }.toMap
    }
  }
}

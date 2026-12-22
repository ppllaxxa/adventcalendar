package advent2026.day2

import scala.collection.mutable

object Part2 {

  var prog = "byoobryorrbbvorbrvryvrvyvbbobbbbvborybyryyovborrbbrvvrrrrbboryroooyyrborbybbbrvvyobvybrbrrrorrybrvbrrroobbbobrbyovyvvrvybybbyyrrrbbvybbbrrrvobovbbrbvyryyybyobyrvybbrvbrbbbryorybrobrvboyyyoovbboryvbvrbbvborrboovobrorrrvyoryyvbvrbyyvryrorvbbbrvbrbyoorrvoobvryyvryyyyvooryrbbbbbobbyyvvrrryyobbbbbryyrbybrrrorrobyrvyyyoovybobbbbbroobyoyrrobryboyrbroyyvyyorobbyrrobrrbrrrorvovryvoorvvvyrbbbybbvrvvbbrbyroybyvvrrbbvrvbbvrrvorrryrbbrvboybrybobbyorbvbrbrrbbyorryyyrobobryoyvbboobbvboorvryooybvvobbrrybryyroyrrbryoroybrrybrvooybobbyrrrobrbvroryrroyrooobovrybbrobyrobrroryyrryoybrrryovvryrrbovbbovbbybyrvvorovboroyryvbvvvyobbrbbvyoovbvvvborybrbyyroobyvoovvoyyyvrovrororvovbbyrbybbbbyobborvvbyooryrvbrvroovrrbvvyyvyovryvyvbybvrrrbyrobrvvoboryybrrbrborvvvyyyrorbyrrrobyvbrrbbyroobrybrybyobyovyrobyrrbybrbrbvvbrbrbyrrvrbyvvvvrobbbybyrobryobovryyrybbvoryyrooybrvoyrrvoybybrvbbbrbrbrrrbrrbbrbybbrvvvybyvroyyrryybrrrryorbobbrrrvbrbbbbboyrrvobyyyobvvoovyobrooyrvbyvor"
  val base = "roygbv"

  def main(args: Array[String]): Unit = {
    val progMap: scala.collection.mutable.Map[Char, Int] = mutable.HashMap()
    for c <- prog do {
      progMap.put(c, progMap.getOrElse(c, 0) + 1)
    }
    println(progMap)
    var distance = 0
    var currentPos = 0
    while (progMap.exists(_._2 > 0)) {
      val availableSteps = progMap.filter((char, number) => number > 0).map((char, number) => char)
      val bestStep = availableSteps.map(char => (char, calcNextDist(currentPos, char))).toList.maxBy(_._2)
      distance += bestStep._2
      currentPos = base.indexOf(bestStep._1)
      progMap.put(bestStep._1, progMap.get(bestStep._1).map(_ - 1).getOrElse(0))
    }
    println(distance)
  }

  private def calcNextDist(currentPos: Int, c: Char) = {
    val index = base.indexOf(c)
    if (index > currentPos)
      index - currentPos
    else
      base.length - currentPos + index
  }
}

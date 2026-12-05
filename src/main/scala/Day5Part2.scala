import scala.annotation.tailrec
import scala.io.Source

@main def Day5Part2(fileName: String): Unit = {

  def computeCapped(command: String, value: String): String =
    command match {
      case "bksp" =>
        if value.length <= 1 then "0" else value.init
      case "oct" =>
        val octal = value.toLong.toOctalString; if (octal.length < 5) octal else value
      case s"$from->$to" =>
        value.replace(from, to)
      case s"/$divider" =>
        (value.toLong / divider.toLong).toString
      case s"*$multiplier" =>
        val multiplied = (value.toLong * multiplier.toLong).toString; if (multiplied.length < 5) multiplied else value
      case s =>
        if (value == "0") s else if (value.length < 4) value + s else value
    }

  @tailrec
  def solution(commands: Set[String], acc: Set[String]): Int = {
    val newAcc = acc.flatMap(value => commands.map(command => computeCapped(command, value)))
    if (newAcc == acc) acc.map(_.toInt).sum else solution(commands, newAcc)
  }

  val source = Source.fromFile(fileName)
  val line = source.getLines().next()
  val commands = line.replace(" ", "").replace("[", "").split("]").toSet

  println(solution(commands, Set("0")))
  source.close()
}
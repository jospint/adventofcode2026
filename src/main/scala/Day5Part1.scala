import scala.io.Source

@main def Day5Part1(fileName: String): Unit = {

  def compute(command: String, value: String): String =
    command match {
      case "bksp" => if value.length <= 1 then "0" else value.init
      case "oct" => value.toLong.toOctalString
      case s"$from->$to" => value.replace(from, to)
      case s"/$divider" => (value.toLong / divider.toLong).toString
      case s"*$multiplier" => (value.toLong * multiplier.toLong).toString
      case s if value == "0" => s
      case s => value + s
    }

  def permutations(commands: Seq[String]): Set[Long] =
    commands.permutations.map(c => compute(c(2), compute(c(1), compute(c(0), "0"))).toLong).toSet

  val source = Source.fromFile(fileName)
  val line = source.getLines().next()
  val commands = line.replace(" ", "").replace("[", "").split("]").toSet
  val result = for {
    x <- commands
    y <- commands
    z <- commands
    values <- permutations(Seq(x, y, z))
  } yield values
  println(result.sum)
  source.close()
}
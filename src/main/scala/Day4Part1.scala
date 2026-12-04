import scala.annotation.tailrec
import scala.collection.parallel.ParSeq
import scala.io.Source

@main def Day4Part1(fileName: String): Unit = {

  def candidateMatch(possibleSolution: String, line: String): Boolean = {
    possibleSolution.take(line.length).zip(line).forall((a, b) => b == '?' || a == b)
  }

  @tailrec
  def calculate(candidatesLeft: Seq[String], line: String): Int = {
    val candidate = candidatesLeft.head
    if (candidatesLeft.isEmpty) {
      line.length
    } else {
      if (candidate.reverse.head == '?') {
        val newCandidates = Seq('r', 'o', 'y', 'g', 'b', 'v').map(candidate.replace('?', _))
        calculate(newCandidates ++ candidatesLeft.tail, line)
      } else {
        val possibleSolution = candidate.repeat(Math.ceil(line.length.toDouble / candidate.length.toDouble).toInt)
        if (candidateMatch(possibleSolution, line)) {
          if (candidate.endsWith("?")) candidate.length - 1 else candidate.length
        } else {
          val newCandidates = candidatesLeft.tail ++ Seq(candidate.concat(line.charAt(candidate.length).toString))
          calculate(newCandidates, line)
        }
      }
    }
  }

  def solution(lines: Seq[String]): Int = {
    lines.map(line => calculate(Seq(line.take(1)), line)).sum
  }

  val source = Source.fromFile(fileName)
  val lines = source.getLines().toSeq
  println(solution(lines))
  source.close()
} 
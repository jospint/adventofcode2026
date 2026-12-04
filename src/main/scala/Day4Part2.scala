import scala.annotation.tailrec
import scala.collection.parallel.ParSeq
import scala.io.Source

@main def Day4Part2(fileName: String): Unit = {

  def matching(x: String, y: String): Boolean =
    x.zip(y).forall((a, b) => a == '?' || b == '?' || a == b)

  @tailrec
  def calculate(line: String, size: Int): Int =
    if (line.grouped(size).forall(matching(line.take(size), _))) size else calculate(line, size + 1)

  val source = Source.fromFile(fileName)
  println(calculate(source.getLines().mkString(""), 1))
  source.close()
}
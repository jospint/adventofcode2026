import java.util
import scala.collection.mutable
import scala.io.Source

@main def Day1Part1(fileName: String): Unit = {
  val source = Source.fromFile(fileName)
  println(Day1Common.getSolution(source.getLines().map(_.toLong).toSeq, true))
  source.close()
} 

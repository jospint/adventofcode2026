import scala.annotation.tailrec
import scala.io.Source

@main def Day2Part1(fileName: String): Unit = {

  @tailrec
  def calculateDistance(remaining: Seq[Char], currentWaypoint: Char, currentDistance: Long): Long = {
    if (remaining.isEmpty) currentDistance
    else {
      val newWaypoint = remaining.head
      val addedDistance = Day2Common.distancesGraph(currentWaypoint)(newWaypoint)
      calculateDistance(remaining.tail, newWaypoint, currentDistance + addedDistance)
    }
  }

  val source = Source.fromFile(fileName)
  val path = source.getLines().next().toSeq
  println(calculateDistance(path, 'r', 0))
  source.close()
} 
import scala.annotation.tailrec
import scala.io.Source

@main def Day2Part2(fileName: String): Unit = {

  @tailrec
  def calculateDistance(remaining: Seq[(Char, Int)], currentWaypointWithCount: (Char, Int), currentDistance: Long): Long = {
    if (remaining.isEmpty) currentDistance
    else {
      val newWaypointWithCount = remaining.head
      val addedDistance = Day2Common.distancesGraph(currentWaypointWithCount._1)(newWaypointWithCount._1) + 6 * (newWaypointWithCount._2 - 1)
      calculateDistance(remaining.tail, newWaypointWithCount, currentDistance + addedDistance)
    }
  }

  val source = Source.fromFile(fileName)
  val path = source.getLines().next().toSeq
  val waypointCounts = Seq('r', 'v', 'b', 'g', 'y', 'o')
    .map(pathWaypoint => (pathWaypoint, path.count(_.equals(pathWaypoint)))).filter((waypoint, count) => count > 0)
  println(calculateDistance(waypointCounts, ('r', 0), 0))

  source.close()
}
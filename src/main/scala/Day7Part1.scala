import scala.annotation.tailrec
import scala.io.Source

@main def Day7Part1(fileName: String): Unit = {

  type NodeId = String
  type Graph = Map[NodeId, AbsoluteCoordinates]
  case class AbsoluteCoordinates(x: Int, y: Int)
  case class RelativeCoordinates(x: Int, y: Int, relativeTo: NodeId)
  case class BetweenCoordinates(a: NodeId, b: NodeId)

  @tailrec
  def buildMap(absoluteCoordinates: Graph, relativeCoordinates: Map[NodeId, RelativeCoordinates], betweenCoordinates: Map[NodeId, BetweenCoordinates]): Graph = {
    val relativeToAbsolute: Map[NodeId, AbsoluteCoordinates] = relativeCoordinates
      .filter((nodeId, relativeCoordinates) =>
        absoluteCoordinates.contains(relativeCoordinates.relativeTo))
      .map { (nodeId, relativeCoordinates) =>
        val relativeToCoordinates: AbsoluteCoordinates = absoluteCoordinates(relativeCoordinates.relativeTo)
        (nodeId -> AbsoluteCoordinates(relativeCoordinates.x + relativeToCoordinates.x, relativeCoordinates.y + relativeToCoordinates.y))
      }
    val betweenToAbsolute: Map[NodeId, AbsoluteCoordinates] = betweenCoordinates
      .filter((nodeId, betweenCoordinates) =>
        absoluteCoordinates.contains(betweenCoordinates.a) && absoluteCoordinates.contains(betweenCoordinates.b))
      .map { (nodeId, betweenCoordinates) =>
        val a = absoluteCoordinates(betweenCoordinates.a)
        val b = absoluteCoordinates(betweenCoordinates.b)

        val absoluteCoordinateX = Math.min(a.x, b.x) + Math.abs(a.x - b.x) / 2
        val absoluteCoordinateY = Math.min(a.y, b.y) + Math.abs(a.y - b.y) / 2

        (nodeId -> AbsoluteCoordinates(absoluteCoordinateX, absoluteCoordinateY))
      }
    val newAbsoluteCoordinates = absoluteCoordinates ++ relativeToAbsolute ++ betweenToAbsolute
    val newRelativeCoordinates = relativeCoordinates.removedAll(relativeToAbsolute.keys)
    val newBetweenCoordinates = betweenCoordinates.removedAll(betweenToAbsolute.keys)
    if (newAbsoluteCoordinates.size == absoluteCoordinates.size) {
      absoluteCoordinates
    } else {
      buildMap(newAbsoluteCoordinates, newRelativeCoordinates, newBetweenCoordinates)
    }
  }

  val source = Source.fromFile(fileName)
  val lines = source.getLines().toSeq
  val absoluteCoordinates: Graph = lines.filter(_.contains(" is at ")).map(_.split(" is at ")).map { line =>
    val nodeId = line.head
    val coordinates = line.tail.head.split(',')
    (nodeId -> AbsoluteCoordinates(coordinates.head.toInt, coordinates.tail.head.toInt))
  }.toMap
  val relativeCoordinates: Map[NodeId, RelativeCoordinates] = lines.filter(_.contains(" from ")).map(_.split(" is ")).map { line =>
    val nodeId = line.head
    val info = line.tail.head.split(" from ")
    val relativeCoordinates = info.head.split(',')
    val from = info.tail.head
    (nodeId -> RelativeCoordinates(relativeCoordinates.head.toInt, relativeCoordinates.tail.head.toInt, from))
  }.toMap
  val betweenCoordinates: Map[NodeId, BetweenCoordinates] = lines.filter(_.contains(" is between ")).map(_.split(" is between ")).map { line =>
    val nodeId = line.head
    val between = line.tail.head.split(" and ")
    (nodeId -> BetweenCoordinates(between.head, between.tail.head))
  }.toMap


  val fullGraph = buildMap(absoluteCoordinates, relativeCoordinates, betweenCoordinates)
  val shovel = fullGraph("SHOVEL")
  println(shovel.x + "," + shovel.y)
  source.close()
}
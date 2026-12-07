import scala.annotation.tailrec
import scala.io.Source

@main def Day6Part2(fileName: String): Unit = {

  type NodeId = Int
  type Graph = Map[NodeId, Set[NodeId]]
  case class Coordinates(x: Int, y: Int)
  type RelativeCoordinates = Map[NodeId, Coordinates]


  @tailrec
  def parseGraph(remaining: Seq[String], acc: Graph): Graph = {
    if (remaining.isEmpty) acc
    else {
      val edgeWithConnections = remaining.head.split('-')
      val edge = edgeWithConnections.head.toInt
      val connections = edgeWithConnections.tail.head.split(',').map(_.toInt).toSet ++ acc.getOrElse(edge, Set())
      val newAcc = acc ++ Map(edge -> connections) ++ connections.map(connection => connection -> (acc.getOrElse(connection, Set()) ++ Set(edge)))
      parseGraph(remaining.tail, newAcc)
    }
  }

  @tailrec
  def removeNodes(remainingNodes: Seq[NodeId], graph: Graph): Graph = {
    if (remainingNodes.isEmpty) graph
    else {
      val nodeToRemove = remainingNodes.head
      val newGraph = graph.removed(nodeToRemove).map((node, edges) => (node, edges.diff(Set(nodeToRemove))))
      removeNodes(remainingNodes.tail, newGraph)
    }
  }

  @tailrec
  def buildCoordinates(remaining: Graph, newVertex: NodeId, minBound: Int, maxBound: Int, acc: RelativeCoordinates): RelativeCoordinates = {
    if (remaining.size == 1) acc
    else {
      val currentLayer = remaining.filter((node, edges) => edges.size < 4)
      val layerCoordinates = buildLayerCoordinates(newVertex, currentLayer.removed(newVertex), currentLayer, minBound, maxBound, acc)
      val nodesToRemove = currentLayer.keys.toSeq
      val trimmedGraph = removeNodes(nodesToRemove, remaining)
      val nextVertex = remaining(newVertex).map(neighborNode => remaining(neighborNode)).reduce(_ intersect _).diff(Set(newVertex)).head
      buildCoordinates(trimmedGraph, nextVertex, minBound + 1, maxBound - 1, acc ++ layerCoordinates ++ Map(nextVertex -> Coordinates(minBound + 1, minBound + 1)))
    }
  }

  @tailrec
  def buildLayerCoordinates(lastProcessed: NodeId, remaining: Graph, outer: Graph, minBound: Int, maxBound: Int, acc: RelativeCoordinates): RelativeCoordinates = {
    if (remaining.isEmpty) acc
    else {
      val neigbours = outer(lastProcessed)
      val outerNodes = neigbours.filter(node => outer.contains(node))
      val nodeA = outerNodes.head
      val nodeB = outerNodes.tail.head
      val existingCoordinates = acc(lastProcessed)
      val newNode = if (acc.contains(nodeA)) nodeB else nodeA
      val newCoordinates: Coordinates = existingCoordinates match {
        case Coordinates(x, y) if x < maxBound && y == minBound => Coordinates(x + 1, minBound)
        case Coordinates(x, y) if x == maxBound && y < maxBound => Coordinates(maxBound, y + 1)
        case Coordinates(x, y) if x > minBound && y == maxBound => Coordinates(x - 1, maxBound)
        case Coordinates(x, y) if x == minBound && y > minBound => Coordinates(minBound, y - 1)
        case Coordinates(_, _) => throw Exception("This should never happen")
      }
      val newAcc = acc ++ Map(newNode -> newCoordinates)
      buildLayerCoordinates(newNode, remaining.removed(newNode), outer, minBound, maxBound, newAcc)
    }
  }

  val source = Source.fromFile(fileName)
  val lines = source.getLines().toSeq
  val graph = parseGraph(lines, Map())

  val vertex = graph.find((node, edges) => edges.size == 2).get
  val coordinates = buildCoordinates(graph, vertex._1, 0, Math.sqrt(graph.size).toInt - 1, Map(vertex._1 -> Coordinates(0, 0)))
  val deltaX = 47 - coordinates(1).x
  val deltaY = 30 - coordinates(1).y
  val realCoordinates = coordinates.map((nodeId, coordinates) => (nodeId -> (coordinates.x + deltaX, coordinates.y + deltaY)))
  val coordinates2026 = realCoordinates(2026)

  println(coordinates2026._1 + "," + coordinates2026._2)

  source.close()
}
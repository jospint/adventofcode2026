import scala.annotation.tailrec
import scala.io.Source

@main def Day6Part1(fileName: String): Unit = {

  type Graph = Map[Int, Set[Int]]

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
  def removeNodes(remainingNodes: Seq[Int], graph: Graph): Graph = {
    if (remainingNodes.isEmpty) graph
    else {
      val nodeToRemove = remainingNodes.head
      val newGraph = graph.removed(nodeToRemove).map((node, edges) => (node, edges.diff(Set(nodeToRemove))))
      removeNodes(remainingNodes.tail, newGraph)
    }
  }

  @tailrec
  def findCenter(graph: Graph): Int = {
    val nodesToRemove = graph.filter((node, edges) => edges.size < 4).keys.toSeq
    val trimmedGraph = removeNodes(nodesToRemove, graph)
    if (trimmedGraph.size == 1) trimmedGraph.keys.head else findCenter(trimmedGraph)
  }

  val source = Source.fromFile(fileName)
  val lines = source.getLines().toSeq
  val graph = parseGraph(lines, Map())
  println(findCenter(graph))
  source.close()
}
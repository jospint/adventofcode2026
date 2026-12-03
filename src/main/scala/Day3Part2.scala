import scala.annotation.tailrec
import scala.collection.parallel.CollectionConverters.*
import scala.collection.parallel.ParSet
import scala.io.Source

@main def Day3Part2(fileName: String): Unit = {

  def treeFromSquare(aTree: Tree, bTree: Tree, deltaX: Int, deltaY: Int) = {
    bTree.x == aTree.x - deltaY && bTree.y == aTree.y + deltaX
  }

  def findPotentialSquare(treeCandidate: Tree, treePotential: Tree, allTrees: ParSet[Tree]): Option[ArbitrarySquare] = {
    val deltaX = treePotential.x - treeCandidate.x
    val deltaY = treePotential.y - treeCandidate.y

    val treeBottomLeftOpt = allTrees.find(treeFromSquare(treePotential, _, deltaX, deltaY))
    treeBottomLeftOpt match {
      case Some(treeBottomLeft) =>
        val treeBottomRightOpt = allTrees.find(treeFromSquare(treeCandidate, _, deltaX, deltaY))
        treeBottomRightOpt match {
          case Some(treeBottomRight) => Some(ArbitrarySquare(Set(treeCandidate, treePotential, treeBottomLeft, treeBottomRight)))
          case None => None
        }
      case None => None
    }
  }

  @tailrec
  def findSquares(remaining: Seq[Tree], acc: ParSet[ArbitrarySquare], allTrees: ParSet[Tree]): ParSet[ArbitrarySquare] = {
    if (remaining.isEmpty) acc
    else {
      val treeCandidate = remaining.head
      val treePotentials = allTrees.filter(tree => tree.x >= treeCandidate.x && tree.y >= treeCandidate.y && tree != treeCandidate)
      val treesToSearch = allTrees.filter(tree => tree.x >= treeCandidate.x || tree.y >= treeCandidate.y)
      val squares = treePotentials.par.flatMap(findPotentialSquare(treeCandidate, _, treesToSearch))
      findSquares(remaining.tail, acc ++ squares, allTrees)
    }
  }

  val source = Source.fromFile(fileName)
  val grid = source.getLines().toSeq.map(_.toCharArray.toSeq)
  val trees = Day3Common.parseForest(grid, Seq(), 0)
  val squares = findSquares(trees, ParSet(), trees.par.toSet)
  println(squares.size)
  source.close()
} 
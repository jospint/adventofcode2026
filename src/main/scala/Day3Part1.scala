import scala.annotation.tailrec
import scala.io.Source

@main def Day3Part1(fileName: String): Unit = {

  def findPotentialSquare(treeCandidate: Tree, treeXMatch: Tree, treeYMatch: Tree, allTrees: Set[Tree]): Option[Square] = {
    val potentialTree = allTrees.find(tree => tree.x == treeXMatch.x && tree.y == treeYMatch.y)
    potentialTree match {
      case Some(newTree) =>
        val rectangle = Square(
          xLeft = Math.min(treeCandidate.x, newTree.x),
          xRight = Math.max(treeCandidate.x, newTree.x),
          yTop = Math.min(treeCandidate.y, newTree.y),
          yBottom = Math.max(treeCandidate.y, newTree.y)
        )
        if (rectangle.xRight - rectangle.xLeft == rectangle.yBottom - rectangle.yTop) Some(rectangle) else None
      case None => None
    }
  }

  @tailrec
  def findSquares(remaining: Seq[Tree], acc: Set[Square], allTrees: Set[Tree]): Set[Square] = {
    if (remaining.isEmpty) acc
    else {
      val treeCandidate = remaining.head
      val treeXMatches = allTrees.filter(tree => tree.y == treeCandidate.y && tree.x != treeCandidate.x)
      val treeYMatches = allTrees.filter(tree => tree.x == treeCandidate.x && tree.y != treeCandidate.y)
      val squares = for {
        xMatch <- treeXMatches
        yMatch <- treeYMatches
        potentialSquare <- findPotentialSquare(treeCandidate, xMatch, yMatch, allTrees)
      } yield potentialSquare
      findSquares(remaining.tail, acc ++ squares, allTrees)
    }
  }

  val source = Source.fromFile(fileName)
  val grid = source.getLines().toSeq.map(_.toCharArray.toSeq)
  val trees = Day3Common.parseForest(grid, Seq(), 0)
  val squares = findSquares(trees, Set(), trees.toSet)
  println(squares.size)

  source.close()
} 
import scala.annotation.tailrec

case class Tree(x: Int, y: Int)
case class Square(xLeft: Int, xRight: Int, yTop: Int, yBottom: Int)
case class ArbitrarySquare(trees: Set[Tree])

object Day3Common {

  @tailrec
  def parseForestRow(remaining: Seq[Char], acc: Seq[Tree], currentX: Int, currentY: Int): Seq[Tree] = {
    if (remaining.isEmpty) acc
    else {
      if (remaining.head == '#') {
        parseForestRow(remaining.tail, acc :+ Tree(currentX, currentY), currentX + 1, currentY)
      } else {
        parseForestRow(remaining.tail, acc, currentX + 1, currentY)
      }
    }
  }

  @tailrec
  def parseForest(remaining: Seq[Seq[Char]], acc: Seq[Tree], currentY: Int): Seq[Tree] = {
    if (remaining.isEmpty) acc
    else {
      val rowTrees = parseForestRow(remaining.head, Seq(), 0, currentY)
      parseForest(remaining.tail, acc ++ rowTrees, currentY + 1)
    }
  }
}
import scala.annotation.tailrec
import scala.io.Source

@main def Day8Part1(fileName: String): Unit = {

  @tailrec
  def generatePassword(current: String, step: Int, pwStart: Int, pwLength: Int): String = {
    val toAppend = current.substring(step - 1, step * 2 - 1).reverse
    val newSeed = current + toAppend
    if (newSeed.length >= pwStart + pwLength) {
      newSeed.substring(pwStart - 1, pwStart + pwLength - 1)
    } else {
      generatePassword(newSeed, step + 1, pwStart, pwLength)
    }
  }

  val source = Source.fromFile(fileName)
  val lines = source.getLines().toSeq
  println(generatePassword("jshtfdmc", 1, 1345, 16))
  source.close()
}
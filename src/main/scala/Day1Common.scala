import scala.collection.mutable

object Day1Common {
  def getSolution(values: Seq[Long], sortByBiggest: Boolean): Long = {
    val buckets = new mutable.HashMap[Long, Int]()
    for {
      value <- values
      _ = if (buckets.contains(value)) {
        buckets.put(value, buckets(value) + 1)
      } else {
        buckets.put(value, 1)
      }
    } yield ()
    val ordered = buckets.toSeq.sortBy((k, v) => v)
    val orderedBuckets = if (sortByBiggest) ordered.reverse else ordered

    val first = orderedBuckets.head
    val second = orderedBuckets.tail.head
    val third = orderedBuckets.tail.tail.head
    first._1 * second._1 * third._1
  }
}

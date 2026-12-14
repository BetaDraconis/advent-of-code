package twentySix.day1

import scala.annotation.tailrec
import scala.io.Source

@main def Day1Puzzle1(): Unit =  {
  val src = Source.fromFile("src/main/scala/twentySix/day1/puzzle-input.txt")
  val file: Iterator[String] = src.getLines()

  @tailrec
  def doCountIdFrequency(lines: Iterator[String], result: Map[String, Int] = Map.empty): Map[String, Int] = {
    if (lines.hasNext) {
      val nextId: String = lines.next()
      val newCount: Int = result.getOrElse(nextId, 0) + 1
      doCountIdFrequency(lines, result.updated(nextId, newCount))
    } else {
      result
    }
  }

  val result: Map[String, Int] = doCountIdFrequency(file)
  println(
    result
      .toSeq
      .sortBy((_, count) => count)
      .takeRight(3)
      .foldLeft(1)((res, item) => res * item._1.toInt)
  )

  src.close()
}

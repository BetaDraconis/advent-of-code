package twentySix.day3

import scala.annotation.tailrec
import scala.collection.immutable.{AbstractSeq, LinearSeq}
import scala.io.{BufferedSource, Source}

@main def Day3Puzzle1(): Unit =  {
  val src: BufferedSource = Source.fromFile("src/main/scala/twentySix/day3/puzzle-input.txt")
  val file: Iterator[String] = src.getLines()

  @tailrec
  def lineToTreeIndexes(line: Seq[Char],
                        currIndex: Int = 0,
                        treeIndexes: Seq[Int] = Nil): Seq[Int] = line match {
    case nextChar +: tail if nextChar == '#' => lineToTreeIndexes(tail, currIndex + 1, treeIndexes :+ currIndex)
    case _ +: tail => lineToTreeIndexes(tail, currIndex + 1, treeIndexes)
    case Nil => treeIndexes
  }

  val treeLocationMatrix: Seq[Seq[Int]] = file.foldLeft(Seq.empty[Seq[Int]])(
    (res, nextLine) => res :+ lineToTreeIndexes(nextLine.toCharArray)
  )

  @tailrec
  def doCheckForLocation(currTreeLocation: Int,
                         leftInLine: Seq[Int],
                         remainingLines: Seq[Seq[Int]],
                         totalSquares: Int = 0): Int =  leftInLine match {
    case Nil => totalSquares
    case nextTreeLocation +: tail =>
      val distanceToNextLocation: Int = nextTreeLocation - currTreeLocation
      val targetRowOpt: Option[Seq[Int]] = remainingLines.drop(distanceToNextLocation - 1).headOption

      val isValidSquare: Boolean = targetRowOpt.fold(false)(
        targetRow => targetRow.contains(currTreeLocation) && targetRow.contains(nextTreeLocation)
      )

      if (isValidSquare) {
        doCheckForLocation(currTreeLocation, tail, remainingLines, totalSquares + 1)
      } else {
        doCheckForLocation(currTreeLocation, tail, remainingLines, totalSquares)
      }
  }

  @tailrec
  def doCheckForLine(currentLine: Seq[Int],
                     remainingLines: Seq[Seq[Int]],
                     totalSquares: Int = 0): Int = (currentLine, remainingLines) match {
    case (_, Nil) => totalSquares
    case (Nil, last +: Nil) => totalSquares
    case (Nil, next +: tail) => doCheckForLine(next, tail, totalSquares)
    case (next +: tail, _) =>
      val newTotalSquares: Int = doCheckForLocation(next, tail, remainingLines, totalSquares)
      doCheckForLine(tail, remainingLines, newTotalSquares)
  }

  val result: Int = doCheckForLine(treeLocationMatrix.head, treeLocationMatrix.tail)
  println(result)

  src.close()
}

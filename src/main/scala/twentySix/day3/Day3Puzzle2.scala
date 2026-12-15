package twentySix.day3

import scala.annotation.tailrec
import scala.collection.immutable.{AbstractSeq, LinearSeq}
import scala.io.{BufferedSource, Source}

@main def Day3Puzzle2(): Unit =  {
  val src: BufferedSource = Source.fromFile("src/main/scala/twentySix/day3/puzzle-input.txt")
  val file: Iterator[String] = src.getLines()

  @tailrec
  def lineToTreeIndexes(line: Seq[Char],
                        lineIndex: Int,
                        currIndex: Int = 0,
                        treeIndexes: Seq[(Int, Int)] = Nil): Seq[(Int, Int)] = line match {
    case nextChar +: tail if nextChar == '#' => lineToTreeIndexes(
      line = tail,
      lineIndex = lineIndex,
      currIndex = currIndex + 1,
      treeIndexes = treeIndexes :+ (currIndex, lineIndex)
    )
    case _ +: tail => lineToTreeIndexes(
      tail,
      lineIndex,
      currIndex + 1,
      treeIndexes
    )
    case Nil => treeIndexes
  }

  val treeCoordinateList: Seq[(Int, Int)] = file.foldLeft(
    (Seq.empty[(Int, Int)], 0)
  )(
    (res, nextLine) => (
      res._1 ++ lineToTreeIndexes(nextLine.toCharArray, res._2),
      res._2 + 1
      )
  )._1

  @tailrec
  def checkForCoordinate(checkItem: (Int, Int),
                         itemsToCheck: Seq[(Int, Int)],
                         checkedItems: Seq[(Int, Int)] = Nil,
                         squaresFound: Int = 0): Int = itemsToCheck match {
    case Nil => squaresFound
    case next +: tail if next._1 <= checkItem._1 || next._2 > checkItem._2 =>
      checkForCoordinate(checkItem, tail, next +: checkedItems, squaresFound)
    case next +: tail =>
      val restOfCoordinates: Seq[(Int, Int)] = tail ++ checkedItems
      val xDiff: Int = next._1 - checkItem._1
      val yDiff: Int = next._2 - checkItem._2
      val bottomLeftCoordinates = (checkItem._1 - yDiff, checkItem._2 + xDiff)
      val bottomRightCoordinates = (next._1 - yDiff, next._2 + xDiff)

      val matchingCoordinates: Int = restOfCoordinates.collect{
        case item if item == bottomLeftCoordinates || item == bottomRightCoordinates => item
      }.length

      if (matchingCoordinates == 2) {
        checkForCoordinate(checkItem, tail, next +: checkedItems, squaresFound + 1)
      } else {
        checkForCoordinate(checkItem, tail, next +: checkedItems, squaresFound)
      }
  }

  @tailrec
  def checkForAllCoordinates(itemsToCheck: Seq[(Int, Int)],
                             checkedItems: Seq[(Int, Int)] = Nil,
                             squaresFound: Int = 0): Int = itemsToCheck match {
    case Nil => squaresFound
    case next +: tail =>
      val restOfCoordinates: Seq[(Int, Int)] = tail ++ checkedItems
      val newSquaresFound: Int = checkForCoordinate(next, restOfCoordinates)
      checkForAllCoordinates(tail, next +: checkedItems, squaresFound + newSquaresFound)
  }

  println(checkForAllCoordinates(treeCoordinateList))

  src.close()
}

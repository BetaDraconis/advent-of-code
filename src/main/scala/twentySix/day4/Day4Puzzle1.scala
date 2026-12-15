package twentySix.day4

import scala.annotation.tailrec
import scala.io.{BufferedSource, Source}

@main def Day4Puzzle1(): Unit = {
  val src: BufferedSource = Source.fromFile("src/main/scala/twentySix/day4/puzzle-input.txt")
  val file: Iterator[String] = src.getLines()

  @tailrec
  def checkInstructionsValid(instructions: Seq[Char],
                             remainingBarcode: Seq[Char],
                             instructionsLength: Int,
                             currInstructionsIndex: Int = 0): Boolean = remainingBarcode match {
    case Nil => true
    case head +: newRemainingBarcode =>
      val currInstructionsChar: Char = instructions(currInstructionsIndex)
      lazy val newInstructionsIndex: Int = (currInstructionsIndex + 1) % instructionsLength

      (currInstructionsChar, head) match {
        case ('?', '?') =>
          checkInstructionsValid(instructions, newRemainingBarcode, instructionsLength, newInstructionsIndex)
        case ('?', _) =>
          val newInstructions: Seq[Char] =
            instructions.take(currInstructionsIndex) ++
              (head +: instructions.drop(currInstructionsIndex + 1))
          checkInstructionsValid(newInstructions, newRemainingBarcode, instructionsLength, newInstructionsIndex)
        case (_, '?') =>
          checkInstructionsValid(instructions, newRemainingBarcode, instructionsLength, newInstructionsIndex)
        case (char1, char2) if char1 == char2 =>
          checkInstructionsValid(instructions, newRemainingBarcode, instructionsLength, newInstructionsIndex)
        case _ =>
          false
      }
    case _ => false
  }

  @tailrec
  def doComputeMinimumInstructions(instructions: Seq[Char],
                                   remainingBarcode: String,
                                   instructionsLength: Int = 1): Int = if (remainingBarcode.nonEmpty) {
    if (checkInstructionsValid(instructions, remainingBarcode, instructionsLength)) {
      instructionsLength
    } else {
      doComputeMinimumInstructions(
        instructions :+ remainingBarcode.head,
        remainingBarcode.drop(1),
        instructionsLength + 1
      )
    }
  } else {
    instructionsLength
  }

  val result = file.foldLeft(0)((totalInstructions, nextBarcode) =>
    totalInstructions +
      nextBarcode
        .headOption
        .map(head => doComputeMinimumInstructions(Seq(head), nextBarcode.tail))
        .getOrElse(0)
  )

  println(result)
  src.close()
}

package twentySix.day2

import scala.annotation.tailrec
import scala.io.{BufferedSource, Source}

@main def Day2Puzzle2(): Unit =  {
  val waypointDict: Map[String, Int] = Map(
    "r" -> 6,
    "o" -> 1,
    "y" -> 2,
    "g" -> 3,
    "b" -> 4,
    "v" -> 5
  )

  val src: BufferedSource = Source.fromFile("src/main/scala/twentySix/day2/puzzle-input.txt")
  val orderedCommands: Seq[Char] = src.toSeq.sortBy(waypoint => waypointDict(waypoint.toString)).reverse

  @tailrec
  def processCommands(location: Int, commands: Seq[Char], distanceTravelled: Int = 0): Int = {
    commands match {
      case Nil => distanceTravelled
      case nextWaypoint +: tail =>
        val nextWaypointValue: Int = waypointDict(nextWaypoint.toString)

        val nextWaypointDistance: Int = if (nextWaypointValue > location) {
          nextWaypointValue - location
        } else {
          (nextWaypointValue + 6) - location
        }

        processCommands(nextWaypointValue, tail, distanceTravelled + nextWaypointDistance)
    }
  }

  println(processCommands(0, orderedCommands))
  
  src.close()
}

package twentySix.day2

import scala.annotation.tailrec
import scala.io.{BufferedSource, Source}

@main def Day2Puzzle1(): Unit =  {
  val waypointDict: Map[String, Int] = Map(
    "r" -> 0,
    "o" -> 1,
    "y" -> 2,
    "g" -> 3,
    "b" -> 4,
    "v" -> 5
  )

  val src: BufferedSource = Source.fromFile("src/main/scala/twentySix/day2/puzzle-input.txt")
  val file: Iterator[Char] = src.iterator
  
  @tailrec
  def processCommands(location: Int, commands: Iterator[Char], distanceTravelled: Int = 0): Int = {
    if (commands.hasNext){
      val nextWaypoint: String = commands.next().toString
      val nextWaypointValue: Int = waypointDict(nextWaypoint)
      
      val nextWaypointDistance: Int = if (nextWaypointValue > location) {
        nextWaypointValue - location
      } else {
        (nextWaypointValue + 6) - location
      }
      
      processCommands(nextWaypointValue, commands, distanceTravelled + nextWaypointDistance)
    } else {
      distanceTravelled
    }
  }
  
  println(processCommands(0, file))
  
  src.close()
}

import scala.collection.mutable.HashMap
class Solving3 {
  def readLines() =
    scala.io.Source.fromFile("inputs/input3.txt").getLines().toVector

  // Part 2
  def process(lines: Vector[String]): Long =
    var res = 0L
    for line <- lines do
      def search(start: Int, left: Int): String =
        if (left == 0) then
          return ""
        var best = (0, 0)
        val maxnum = line.zipWithIndex.drop(start).dropRight(left-1).maxBy(_._1.toInt)
        best = (maxnum._1.toString.toInt, maxnum._2)
        return best._1.toString() + search(best._2+1, left-1)
      val number = search(0, 12)
      res += number.toLong
    res

  // Part 1
  def process1(lines: Vector[String]): Long =
    var res = 0L
    for line <- lines do
      val highestStarter = line.dropRight(1).maxBy(_.toInt)
      val starti = line.indexOf(highestStarter)
      val withoutstart = line.zipWithIndex.filter(_._2 > starti).map(_._1)
      val highestSecond = withoutstart.maxBy(_.toInt)
      val number = (highestStarter.toString + highestSecond.toString).toInt
      res += number
    res

}
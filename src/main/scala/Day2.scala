import scala.collection.mutable.HashMap
class Solving2 {
  def readLines() =
    scala.io.Source.fromFile("inputs/input2.txt").getLines().toVector

  // Part 2
  def process(lines: Vector[String]): Long =
    var res = 0L
    val everything = lines(0)
    for (range <- everything.split(",")) do
      val first = range.split("-")(0)
      val second = range.split("-")(1)
      val numbers = (first.toLong to second.toLong)
      for num <- numbers do
        val strnum = num.toString
        val strlen = strnum.length()
        var done = false
        for length <- (1 to strlen/2) do
          if (!done && strlen % length == 0) then   
            var lastsub = ""
            var failed = false
            for (startpos <- Range(0, strlen, length)) do 
              val sub = strnum.substring(startpos, startpos+length)
              if lastsub == "" then
                lastsub = sub
              else if sub != lastsub then
                failed = true
            if !failed then
              res += num
              done = true

    res

  // Part 1
  def process1(lines: Vector[String]): Long =
    var res = 0L
    val everything = lines(0)
    for (range <- everything.split(",")) do
      val first = range.split("-")(0)
      val second = range.split("-")(1)
      val numbers = (first.toLong to second.toLong)
      for num <- numbers do
        val strnum = num.toString
        val strlen = strnum.length()
        val length = strlen/2
        val sub = strnum.substring(0, length)
        val sub2 = strnum.substring(length, length*2)
        if sub == sub2 && strnum.length()%2 == 0 then
          res += num

    res

}
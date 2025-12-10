class Solving1 {
  def readLines() =
    scala.io.Source.fromFile("inputs/input1.txt").getLines().toVector

  // Part 2
  def process(lines: Vector[String]): Int =
    var res = 0
    var pos = 50
    lines.foreach(
      line =>
        var diff = 0
        if (line.startsWith("L")) then
          diff = -line.tail.toInt
        else
          diff = line.tail.toInt
        pos += diff
        res += (math.min(pos+1, pos-diff) to math.max(pos-diff, pos-1)).count(_ % 100 == 0)
    )
    res

  // Part 1
  def process1(lines: Vector[String]): Int =
    var res = 0
    var pos = 50
    lines.foreach(
      line =>
        if (line.startsWith("L")) then
          pos -= line.tail.toInt
        else
          pos += line.tail.toInt
        if pos%100 == 0 then
          res += 1
    )
    res
    
}
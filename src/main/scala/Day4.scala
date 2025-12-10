import scala.collection.mutable.HashMap
class Solving4 {
  def readLines() =
    scala.io.Source.fromFile("inputs/input4.txt").getLines().toVector

  // Part 2
  def process(lines: Vector[String]): Long =
    var res = 0L
    // Load to grid utility
    val grid = Grid(lines.length, lines(0).length, 0)
    for i <- lines.indices do
      for j <- lines(i).indices do
        grid.set((i, j), (if lines(i)(j).toString == "@" then 1 else 0))
    // Recursive search
    def search(): Unit =
      var continue = false
      for pos <- grid.iterator do
        if grid(pos) == 1 then
          if grid.getNeighborsDiagonal(pos).count(grid(_) == 1) < 4 then
            res += 1
            continue = true
            grid.set(pos, 0)
      if continue then
        search()
    search()
    res

  // Part 1
  def process1(lines: Vector[String]): Long =
    var res = 0L
    // Load to grid utility
    val grid = Grid(lines.length, lines(0).length, 0)
    for i <- lines.indices do
      for j <- lines(i).indices do
        grid.set((i, j), (if lines(i)(j).toString == "@" then 1 else 0))
    // Count valids
    res = grid.count(roll => grid(roll) == 1 && grid.getNeighborsDiagonal(roll).count(grid(_) == 1) < 4)
    res

}
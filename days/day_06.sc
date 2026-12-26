//> using scala 3
//> using toolkit default

import scala.annotation.tailrec

def parse(filepath: String): Vector[Vector[Int]] =
  val path = os.Path(filepath, base = os.pwd)
  if !os.exists(path) then
    println(s"file not found: $path")
    Vector.empty
  else
    os.read
      .lines(path)
      .map(l =>
        l.replace('-', ' ').replace(',', ' ').split(' ').toVector.map(s => s.toInt)
      )
      .toVector

def grid(input: Vector[Vector[Int]]): Map[Int, Set[Int]] =
  input
    .flatMap {
      case id +: neighbors =>
        neighbors.flatMap(n => Vector(id -> n, n -> id))
      case _ => Vector.empty
    }
    .groupBy((from, to) => from)
    .map((id, edges) => id -> edges.map((from, to) => to).toSet)

def corners(grid: Map[Int, Set[Int]]): Vector[Int] =
  grid.filter((id, neighbors) => neighbors.size == 2).map((id, neighbors) => id).toVector

def bfs(grid: Map[Int, Set[Int]], corner: Int): Map[Int, Int] =

  @tailrec
  def inner(queue: Vector[Int], distances: Map[Int, Int]): Map[Int, Int] =
    if queue.isEmpty then distances
    else
      val current = queue.head
      val missing = grid(current).toSet.diff(distances.keySet)
      inner(
        queue.tail ++ missing.toVector,
        distances ++ missing.map(id => id -> (distances(current) + 1)).toMap
      )

  inner(Vector(corner), Map(corner -> 0))

def part1(grid: Map[Int, Set[Int]]): Int =
  corners(grid)
    .map(c => bfs(grid, c).toSet)
    .reduce((s1, s2) => s1 & s2)
    .map((id, distance) => id)
    .head

def test(result: Int, expected: Int): Unit =
  assert(result == expected, s"Expected $expected, but got $result")

test(part1(grid(parse("tests/day_06"))), 6)

println(s"Part 1: ${part1(grid(parse("inputs/day_06")))}")

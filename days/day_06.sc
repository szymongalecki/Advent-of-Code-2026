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

def part2(
    grid: Map[Int, Set[Int]],
    id: Int,
    t1: (Int, Int),
    t2: (Int, Int),
    t3: (Int, Int)
): (Int, Int) =
  // orient corners and find side length
  val threeCorners = corners(grid).take(3)
  val middleCorner = threeCorners
    .map(c => c -> bfs(grid, c).filterKeys(threeCorners.contains))
    .map((c, d) => c -> d.valuesIterator.distinct.size)
    .minBy(((c, s) => s))
    ._1
  val Vector(firstAdjacentCorner, secondAdjacentCorner) =
    threeCorners.filter(c => c != middleCorner)
  val side = bfs(grid, middleCorner)(firstAdjacentCorner)

  // use two adjacent corners to create local coordinates for lights
  val bfsFromMiddleCorner = bfs(grid, middleCorner)
  val bfsFromFirstAdjacentCorner = bfs(grid, firstAdjacentCorner)
  val localCoordinates = bfsFromMiddleCorner.keySet
    .map(id => (id, bfsFromMiddleCorner(id), bfsFromFirstAdjacentCorner(id)))
    .map((id, d1, d2) => id -> ((d1 + d2 - side) / 2, (d1 - d2 + side) / 2))
    .toMap

  // get local coordinates for p1, p2, p3
  val (x1, y1) = localCoordinates(1)
  val (x2, y2) = localCoordinates(2)
  val (x3, y3) = localCoordinates(3)

  // local matrix with columns (p2-p1) and (p3-p1)
  val a = x2 - x1
  val b = x3 - x1
  val c = y2 - y1
  val d = y3 - y1
  val determinant = a * d - b * c

  // express (p - p1) using multiples u and v of the two non-parallel vectors (p2 - p1) and (p3 - p1)
  val (x, y) = localCoordinates(id)
  val u = (d * (x - x1) - b * (y - y1))
  val v = (-c * (x - x1) + a * (y - y1))

  // target coordinates for p1, p2, p3
  val (t1x, t1y) = t1
  val (t2x, t2y) = t2
  val (t3x, t3y) = t3

  // add multiples u and v of target vectors (t2 - t1) and (t3 - t1) to (t1x, t1y)
  val tx = t1x + (u * (t2x - t1x) + v * (t3x - t1x)) / determinant
  val ty = t1y + (u * (t2y - t1y) + v * (t3y - t1y)) / determinant
  (tx, ty)

def part1(grid: Map[Int, Set[Int]]): Int =
  corners(grid)
    .map(c => bfs(grid, c).toSet)
    .reduce((s1, s2) => s1 & s2)
    .map((id, distance) => id)
    .head

def test(result: Int | (Int, Int), expected: Int | (Int, Int)): Unit =
  assert(result == expected, s"Expected $expected, but got $result")

test(part1(grid(parse("tests/day_06"))), 6)
test(part2(grid(parse("tests/day_06")), 7, (11, 20), (10, 22), (12, 20)), (12, 22))

println(s"Part 1: ${part1(grid(parse("inputs/day_06")))}")
println(
  s"Part 2: ${part2(grid(parse("inputs/day_06")), 2026, (47, 30), (29, 59), (56, 35))}"
)

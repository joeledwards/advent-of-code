package com.buzuli.advent.days

import com.buzuli.advent.{AdventContext, AdventDay}

import scala.annotation.tailrec
import scala.concurrent.{ExecutionContext, Future}
import scala.language.postfixOps

object day3 extends AdventDay(3) {
  override def puzzles(implicit ec: ExecutionContext): List[AdventContext => Future[String]] = {
    List(puzzle1, puzzle2)
  }

  def puzzle1(context: AdventContext)(implicit ec: ExecutionContext): Future[String] = Future {
    s"${solution1}"
  }

  def puzzle2(context: AdventContext)(implicit ec: ExecutionContext): Future[String] = Future {
    s"${solution2}"
  }

  case class Grid(xMax: Int, yMax: Int)
  case class Point(x: Int, y: Int)

  def solution1: Long = {
    val populatedRows = lines
      .zipWithIndex
      .map({ case (line, y) =>
        line
          .toList
          .zipWithIndex
          .flatMap({ case (candidate, x) =>
            candidate match {
              case '#' => Some(Point(x, y))
              case _ => None
            }
          })
      })
      .filter(_.nonEmpty)

    val allPoints = populatedRows.flatten.toSet
    val xMax: Int = allPoints.map(_.x).max
    val yMax: Int = allPoints.map(_.y).max
    implicit val grid = Grid(xMax, yMax)

    def isSquare(point: Point, candidate: Point): Boolean = {
      val xDelta = candidate.x - point.x
      val yEnd = point.y + xDelta

      if (yEnd > grid.yMax) {
        false
      } else if (!allPoints.contains(Point(point.x, yEnd))) {
        false
      } else if (!allPoints.contains(Point(candidate.x, yEnd))) {
        false
      } else {
        true
      }
    }

    def countSquares(row: List[Point]): Long = {
      row match {
        case Nil => 0L
        case _ :: Nil => 0L
        case point :: rest => {
          val sourcedSquares: Long = rest map { candidate =>
            if (isSquare(point, candidate)) 1L else 0L
          } sum

          sourcedSquares + countSquares(rest)
        }
      }
    }

    populatedRows
      .map(countSquares)
      .sum
  }

  case class Square(a: Point, b: Point) {
    private val xDelt: Int = b.x - a.x
    private val yDelt: Int = b.y - a.y
    val c: Point = Point(b.x - yDelt, b.y + xDelt)
    val d: Point = Point(a.x - yDelt, a.y + xDelt)
  }

  def solution2: Long = {
    // 1. Describe a square having the maximum width and height permitted by the
    //    point to the upper left.
    // 2. Filter to all points fitting within that square.
    // 3. For each point, calculate the other points that will complete the square.
    // 4. Determine if the remaining two points are in the all-points set.

    val populatedRows = lines
      .zipWithIndex
      .map({ case (line, y) =>
        line
          .toList
          .zipWithIndex
          .flatMap({ case (candidate, x) =>
            candidate match {
              case '#' => Some(Point(x, y))
              case _ => None
            }
          })
      })
      .filter(_.nonEmpty)

    val allPoints = populatedRows.flatten.toSet
    val xMax: Int = allPoints.map(_.x).max
    val yMax: Int = allPoints.map(_.y).max


    // While the ideal solution computes everything within a quarter circle
    // starting with this point at the upper left, we will just use a square
    // instead, as it is nearly as efficient
    //
    // o _ _ _    o _ _ _
    // |     /    |       |
    // |   /      |       |
    // | /        | _ _ _ |
    def sweepFilter(origin: Point, candidates: Set[Point]): Set[Point] = {
      candidates
        .filter({ candidate =>
          if (candidate.y < origin.y) {
            false
          } else if (candidate.x <= origin.x) {
            false
          } else {
            true
          }
        })
    }

    def validateSquare(origin: Point)(candidate: Point): Boolean = {
      val square = Square(origin, candidate)
      val isValid = allPoints.contains(square.c) && allPoints.contains(square.d)
      if (isValid) {
        val s = square
        //println(s"Valid Candidate Square: (${s.a.x},${s.a.y}) (${s.b.x},${s.b.y})")
        //println(s"                        (${s.d.x},${s.d.y}) (${s.c.x},${s.c.y})")
      }
      isValid
    }

    def countSquares(row: Seq[Point], priorCandidates: Set[Point]): Long = {
      row match {
        case Nil => 0L
        case origin :: rest => {
          val candidates = sweepFilter(origin, priorCandidates)
          val count = candidates.toSeq.count(validateSquare(origin))
          //println(s"(${origin.x},${origin.y}) => $count")
          count + countSquares(rest, candidates)
        }
      }
    }

    populatedRows
      .map(countSquares(_, allPoints))
      .sum
  }
}

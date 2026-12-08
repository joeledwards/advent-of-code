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
    val c: Point = Point(b.x - (b.y - a.y), b.y + (b.x - a.x))
    val d: Point = Point(c.x - (b.x - a.x), c.y - (b.y - a.y))
  }

  def solution2: Long = {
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

    def countSquares(point: Point, priorCandidates: Set[Point]): Long = {
      //val candidates = priorCandidates.filter()
      0L
    }

    populatedRows
      .map({ row =>

      })

    // 1. Describe a square having the maximum width and height permitted by the
    //    point to the upper left.
    // 2. Filter to all points fitting within that square.
    // 3. For each point, calculate the other points that will complete the square.
    // 4. Determine if the remaining two points are in the all-points set.
    lines.length
  }
}

package com.buzuli.advent.days

import com.buzuli.UnitSpec
import com.buzuli.advent.days.day3.{Point, Square}

class day3spec extends UnitSpec {
  "Square" when {
    "Calculating c and d from a and b" should {
      "Correctly compute the points" in {
        Square(Point(3, 0), Point(4, 2)).c shouldBe Point(2, 3)
        Square(Point(3, 0), Point(4, 2)).d shouldBe Point(1, 1)

        Square(Point(1, 0), Point(3, 1)).c shouldBe Point(2, 3)
        Square(Point(1, 0), Point(3, 1)).d shouldBe Point(0, 2)
      }
    }
  }
}

//......
//......
//..#...
//....#.
//.#....
//...#..

package com.buzuli.advent.days

import com.buzuli.UnitSpec
import com.buzuli.advent.days.day3.{Point, Square}

class day3spec extends UnitSpec {
  "Square" when {
    "Calculating c and d from a and b" should {
      "Correctly compute the points" in {
        Square(Point(2, 2), Point(3, 2)).c shouldBe Point(3, 3)
        Square(Point(2, 2), Point(3, 2)).d shouldBe Point(2, 3)

        Square(Point(2, 2), Point(4, 3)).c shouldBe Point(4, 5)
        Square(Point(2, 2), Point(4, 3)).d shouldBe Point(1, 4)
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

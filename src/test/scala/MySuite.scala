import Color.*

class MySuite extends munit.FunSuite {
  val EMPTY_BOARD: Board = Board.empty(size = 19)

  test("PlaceStone succeeds on empty board") {
    val coords = Coordinates(col = 0, row = 0)
    val result = update(
      EMPTY_BOARD,
      PlaceStone(coordinates = coords, color = Black)
    )

    val expected = Board(
      size = 19,
      currentPlayer = White,
      stones = Map(coords -> Stone(Black))
    )
    assertEquals(result, Right(expected))
  }

  test("PlaceStone succeeds on board with stones at other positions") {
    val existingCoords = Coordinates(col = 1, row = 1)
    val board = Board(
      size = 19,
      currentPlayer = Black,
      stones = Map(existingCoords -> Stone(White))
    )
    val coords = Coordinates(col = 0, row = 0)
    val result = update(
      board,
      PlaceStone(coordinates = coords, color = Black)
    )

    val expected = Board(
      size = 19,
      currentPlayer = White,
      stones = Map(
        existingCoords -> Stone(White),
        coords -> Stone(Black)
      )
    )
    assertEquals(result, Right(expected))
  }

  test("PlaceStone fails when stone already exists at coordinates") {
    val coords = Coordinates(col = 0, row = 0)
    val board = Board(
      size = 19,
      currentPlayer = White,
      stones = Map(coords -> Stone(Black))
    )
    val result = update(
      board,
      PlaceStone(coordinates = coords, color = White)
    )

    assertEquals(result, Left(s"Stone already exists at $coords."))
  }

  test("PlaceStone fails when the wrong player tries to place a stone") {
    val result = update(
      EMPTY_BOARD,
      PlaceStone(coordinates = Coordinates(col = 0, row = 0), color = White)
    )

    assertEquals(result, Left(s"It's not $White's turn."))
  }

  test("isAdjacent returns true for horizontally adjacent positions (right)") {
    val first = Coordinates(col = 5, row = 5)
    val second = Coordinates(col = 6, row = 5)
    assert(isAdjacent(first, second))
    assert(isAdjacent(second, first))
  }

  test("isAdjacent returns true for vertically adjacent positions") {
    val first = Coordinates(col = 5, row = 5)
    val second = Coordinates(col = 5, row = 4)
    assert(isAdjacent(first, second))
    assert(isAdjacent(second, first))
  }

  test("isAdjacent returns false for diagonally positioned coordinates") {
    val first = Coordinates(col = 5, row = 5)
    val second = Coordinates(col = 6, row = 6)
    assert(!isAdjacent(first, second))
    assert(!isAdjacent(second, first))
  }

  test("isAdjacent returns false for same coordinates") {
    val coords = Coordinates(col = 5, row = 5)
    assert(!isAdjacent(coords, coords))
  }

  test("isAdjacent returns false for distant coordinates") {
    val first = Coordinates(col = 0, row = 0)
    val second = Coordinates(col = 10, row = 10)
    assert(!isAdjacent(first, second))
    assert(!isAdjacent(second, first))
  }

  test("isAdjacent returns false for coordinates two steps apart horizontally") {
    val first = Coordinates(col = 5, row = 5)
    val second = Coordinates(col = 7, row = 5)
    assert(!isAdjacent(first, second))
    assert(!isAdjacent(second, first))
  }

  test("isAdjacent returns false for coordinates two steps apart vertically") {
    val first = Coordinates(col = 5, row = 5)
    val second = Coordinates(col = 5, row = 7)
    assert(!isAdjacent(first, second))
    assert(!isAdjacent(second, first))
  }
}

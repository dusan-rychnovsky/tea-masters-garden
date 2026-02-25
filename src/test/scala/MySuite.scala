import Color.*

class PlaceStoneTests extends munit.FunSuite {
  private val emptyBoard: Board = Board.empty(size = 19)

  private def placeStone(board: Board, coords: Coordinates, color: Color): Either[String, Board] =
    update(board, PlaceStone(coords, color))

  test("should place black stone on empty board and switch to white player") {
    val coords = Coordinates(col = 0, row = 0)
    val result = placeStone(emptyBoard, coords, Black)

    val expected = Board(
      size = 19,
      currentPlayer = White,
      stones = Map(coords -> Stone(Black))
    )
    assertEquals(result, Right(expected))
  }

  test("should place stone on board with existing stones at other positions") {
    val existingCoords = Coordinates(col = 1, row = 1)
    val board = Board(
      size = 19,
      currentPlayer = Black,
      stones = Map(existingCoords -> Stone(White))
    )
    val coords = Coordinates(col = 0, row = 0)
    val result = placeStone(board, coords, Black)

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

  test("should reject placing stone when position is already occupied") {
    val coords = Coordinates(col = 0, row = 0)
    val board = Board(
      size = 19,
      currentPlayer = White,
      stones = Map(coords -> Stone(Black))
    )
    val result = placeStone(board, coords, White)
    assertEquals(result, Left(s"Stone already exists at $coords."))
  }

  test("should reject placing stone when wrong player tries to move") {
    val result = placeStone(emptyBoard, Coordinates(col = 0, row = 0), White)
    assertEquals(result, Left(s"It's not $White's turn."))
  }
}

class CoordinatesTests extends munit.FunSuite {
  private val center = Coordinates(col = 5, row = 5)

  private def assertAdjacent(first: Coordinates, second: Coordinates): Unit = {
    assert(isAdjacent(first, second))
    assert(isAdjacent(second, first))
  }

  private def assertNotAdjacent(first: Coordinates, second: Coordinates): Unit = {
    assert(!isAdjacent(first, second))
    assert(!isAdjacent(second, first))
  }

  test("should be adjacent horizontally") {
    assertAdjacent(center, Coordinates(col = 6, row = 5))
  }

  test("should be adjacent vertically") {
    assertAdjacent(center, Coordinates(col = 5, row = 4))
  }

  test("should not be adjacent diagonally") {
    assertNotAdjacent(center, Coordinates(col = 6, row = 6))
  }

  test("should not be adjacent to itself") {
    assert(!isAdjacent(center, center))
  }

  test("should not be adjacent when far apart") {
    assertNotAdjacent(Coordinates(col = 0, row = 0), Coordinates(col = 10, row = 10))
  }

  test("should not be adjacent when two steps horizontally") {
    assertNotAdjacent(center, Coordinates(col = 7, row = 5))
  }

  test("should not be adjacent when two steps vertically") {
    assertNotAdjacent(center, Coordinates(col = 5, row = 7))
  }
}

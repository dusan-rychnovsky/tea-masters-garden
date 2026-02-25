import Color.*
import Coordinates.Coordinate

class PlaceStoneTests extends munit.FunSuite {
  private val emptyBoard: Board = Board.empty(size = 19)

  private def placeStone(board: Board, coords: Coordinates, color: Color): Either[String, Board] =
    update(board, PlaceStone(coords, color))

  test("should place black stone on empty board and switch to white player") {
    val coords = Coordinates.unsafe(col = 0, row = 0)
    val result = placeStone(emptyBoard, coords, Black)

    val expected = Board(
      size = 19,
      currentPlayer = White,
      stones = Map(coords -> Stone(Black))
    )
    assertEquals(result, Right(expected))
  }

  test("should place stone on board with existing stones at other positions") {
    val existingCoords = Coordinates.unsafe(col = 1, row = 1)
    val board = Board(
      size = 19,
      currentPlayer = Black,
      stones = Map(existingCoords -> Stone(White))
    )
    val coords = Coordinates.unsafe(col = 0, row = 0)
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
    val coords = Coordinates.unsafe(col = 0, row = 0)
    val board = Board(
      size = 19,
      currentPlayer = White,
      stones = Map(coords -> Stone(Black))
    )
    val result = placeStone(board, coords, White)
    assertEquals(result, Left(s"Stone already exists at $coords."))
  }

  test("should reject placing stone when wrong player tries to move") {
    val result = placeStone(emptyBoard, Coordinates.unsafe(col = 0, row = 0), White)
    assertEquals(result, Left(s"It's not $White's turn."))
  }
}

class CoordinatesTests extends munit.FunSuite {
  private val center = Coordinates.unsafe(col = 5, row = 5)

  private def assertAdjacent(first: Coordinates, second: Coordinates): Unit = {
    assert(isAdjacent(first, second))
    assert(isAdjacent(second, first))
  }

  private def assertNotAdjacent(first: Coordinates, second: Coordinates): Unit = {
    assert(!isAdjacent(first, second))
    assert(!isAdjacent(second, first))
  }

  test("should be adjacent horizontally") {
    assertAdjacent(center, Coordinates.unsafe(col = 6, row = 5))
  }

  test("should be adjacent vertically") {
    assertAdjacent(center, Coordinates.unsafe(col = 5, row = 4))
  }

  test("should not be adjacent diagonally") {
    assertNotAdjacent(center, Coordinates.unsafe(col = 6, row = 6))
  }

  test("should not be adjacent to itself") {
    assert(!isAdjacent(center, center))
  }

  test("should not be adjacent when far apart") {
    assertNotAdjacent(Coordinates.unsafe(col = 0, row = 0), Coordinates.unsafe(col = 10, row = 10))
  }

  test("should not be adjacent when two steps horizontally") {
    assertNotAdjacent(center, Coordinates.unsafe(col = 7, row = 5))
  }

  test("should not be adjacent when two steps vertically") {
    assertNotAdjacent(center, Coordinates.unsafe(col = 5, row = 7))
  }
}

class CoordinateTests extends munit.FunSuite:
  val boardSize = 19

  test("should create Coordinate for value at lower bound") {
    assertEquals(Coordinate(1, boardSize), Some(Coordinate.unsafe(1)))
  }

  test("should create Coordinate for value at upper bound") {
    assertEquals(Coordinate(19, boardSize), Some(Coordinate.unsafe(19)))
  }

  test("should create Coordinate for a value in the middle of the range") {
    assertEquals(Coordinate(10, boardSize), Some(Coordinate.unsafe(10)))
  }

  test("should return None for value below lower bound") {
    assertEquals(Coordinate(0, boardSize), None)
  }

  test("should return None for value above upper bound") {
    assertEquals(Coordinate(20, boardSize), None)
  }

  test("should return None for negative value") {
    assertEquals(Coordinate(-1, boardSize), None)
  }


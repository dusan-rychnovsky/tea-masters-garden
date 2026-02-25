import Coordinates.Coordinate

@main def hello(): Unit =
  println("Hello world!")

object Coordinates:
  opaque type Coordinate = Int

  object Coordinate:
    def apply(n: Int, boardSize: Int): Option[Coordinate] =
      Option.when(n >= 1 && n <= boardSize)(n)
    def unsafe(n: Int): Coordinate = n

  extension (c: Coordinate)
    def value: Int = c

  def unsafe(col: Int, row: Int): Coordinates =
    Coordinates(col = Coordinate.unsafe(col), row = Coordinate.unsafe(row))

case class Coordinates(col: Coordinate, row: Coordinate)

def isAdjacent(first: Coordinates, second: Coordinates): Boolean =
  val rowDist = math.abs(first.row.value - second.row.value)
  val colDist = math.abs(first.col.value - second.col.value)
  (rowDist == 1 && colDist == 0) || (rowDist == 0 && colDist == 1)

enum Color:
  case Black, White
  def opposite: Color =
    this match
      case Black => White
      case White => Black

case class Stone(color: Color)

case class Board(size: Int, currentPlayer: Color, stones: Map[Coordinates, Stone])

object Board:
  def empty(size: Int): Board =
    Board(size = size, currentPlayer = Color.Black, stones = Map.empty)

sealed trait Command
case class PlaceStone(coordinates: Coordinates, color: Color) extends Command

def update(board: Board, command: Command): Either[String, Board] =
  command match
    case PlaceStone(coordinates, color) =>
      if color != board.currentPlayer then
        Left(s"It's not $color's turn.")
      else if board.stones.contains(coordinates) then
        Left(s"Stone already exists at $coordinates.")
      else
        val stone = Stone(color)
        Right(board.copy(
          currentPlayer = color.opposite,
          stones = board.stones + (coordinates -> stone)
        ))

case class Group(stones: Set[Coordinates])

def groups(board: Board, color: Color): Set[Group] =
  val coords = board.stones
    .filter { case (_, stone) => stone.color == color }
    .keys
  var groups: Set[Set[Coordinates]] = Set()
  for c <- coords do
    val adjacentGroups = groups.filter(group => group.exists(isAdjacent(c, _)))
    val newGroup = adjacentGroups.flatten + c
    groups --= adjacentGroups
    groups += newGroup
  groups.map(group => Group(group))

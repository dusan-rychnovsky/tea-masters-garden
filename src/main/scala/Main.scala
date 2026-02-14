@main def hello(): Unit =
  println("Hello world!")

case class Coordinates(col: Int, row: Int)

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

object Main extends App {

  case class Position(file: Char, rank: Int) {
    override def toString: String = s"$file$rank"
  }

  sealed trait Color
  case object White extends Color
  case object Black extends Color

  sealed trait PieceKind
  case object Pawn   extends PieceKind
  case object Knight extends PieceKind
  case object Bishop extends PieceKind
  case object Rook   extends PieceKind
  case object Queen  extends PieceKind
  case object King   extends PieceKind

  case class Piece(color: Color, kind: PieceKind) {
    def symbol: Char = {
      val c = kind match {
        case Pawn   => 'P'
        case Knight => 'N'
        case Bishop => 'B'
        case Rook   => 'R'
        case Queen  => 'Q'
        case King   => 'K'
      }
      if (color == White) c else c.toLower
    }
  }

  case class Board(pieces: Map[Position, Piece]) {
    def apply(p: Position): Option[Piece] = pieces.get(p)

    def move(from: Position, to: Position): Board =
      pieces.get(from) match {
        case None => this
        case Some(piece) => Board((pieces - from - to) + (to -> piece))
      }

    def render(): String = {
      val sb = new StringBuilder
      sb.append("  +------------------------+\n")
      for (rank <- 8 to 1 by -1) {
        sb.append(s"$rank |")
        for (file <- 'a' to 'h') {
          val sym = apply(Position(file, rank)).map(_.symbol).getOrElse(' ')
          sb.append(s" $sym ")
        }
        sb.append("|\n")
      }
      sb.append("  +------------------------+\n")
      sb.append("    a  b  c  d  e  f  g  h\n")
      sb.toString
    }
  }

  object Board {
    def initial: Board = {
      val backRank = Vector(Rook, Knight, Bishop, Queen, King, Bishop, Knight, Rook)
      val files = 'a' to 'h'

      val whitePieces =
        files.zip(backRank).map { case (f, k) => Position(f, 1) -> Piece(White, k) }.toMap ++
        files.map(f => Position(f, 2) -> Piece(White, Pawn)).toMap

      val blackPieces =
        files.zip(backRank).map { case (f, k) => Position(f, 8) -> Piece(Black, k) }.toMap ++
        files.map(f => Position(f, 7) -> Piece(Black, Pawn)).toMap

      Board(whitePieces ++ blackPieces)
    }
  }

  // ---------- MOVE VALIDATION ----------

  import scala.math.abs

  /** Is the path clear for sliding pieces (bishop/rook/queen)? */
  def pathClear(board: Board, from: Position, to: Position): Boolean = {
    val df = (to.file - from.file).sign
    val dr = (to.rank - from.rank).sign
    var f = (from.file + df).toChar
    var r = from.rank + dr
    var clear = true
    while (clear && (f != to.file || r != to.rank)) {
      if (board(Position(f, r)).isDefined) clear = false
      f = (f + df).toChar
      r = r + dr
    }
    clear
  }

  /** Is `to` a legal destination for the piece at `from`? */
  def isLegalMove(board: Board, from: Position, to: Position): Boolean = {
    if (from == to) return false

    val pieceOpt = board(from)
    if (pieceOpt.isEmpty) return false

    val piece = pieceOpt.get

    board(to) match {
      case Some(target) if target.color == piece.color => return false
      case _ =>
    }

    val df = to.file - from.file
    val dr = to.rank - from.rank
    val adf = abs(df)
    val adr = abs(dr)
    val forward = if (piece.color == White) 1 else -1

    piece.kind match {
      case Pawn =>
        if (df == 0 && dr == forward) board(to).isEmpty
        else if (df == 0 && dr == 2 * forward) {
          val startRank = if (piece.color == White) 2 else 7
          from.rank == startRank &&
            board(Position(from.file, from.rank + forward)).isEmpty &&
            board(to).isEmpty
        }
        else if (adf == 1 && dr == forward) board(to).isDefined
        else false

      case Knight => (adf, adr) match {
        case (1, 2) | (2, 1) => true
        case _ => false
      }

      case Bishop =>
        adf == adr && adf > 0 && pathClear(board, from, to)

      case Rook =>
        (df == 0 || dr == 0) && (adf + adr) > 0 && pathClear(board, from, to)

      case Queen =>
        (adf == adr || df == 0 || dr == 0) && (adf + adr) > 0 && pathClear(board, from, to)

      case King =>
        adf <= 1 && adr <= 1 && (adf + adr) > 0
    }
  }

  // ---------- CHECK / CHECKMATE ----------

  def opponent(color: Color): Color =
    if (color == White) Black else White

  def piecesOf(board: Board, color: Color): List[(Position, Piece)] =
    board.pieces.toList.filter { case (_, p) => p.color == color }

  def findKing(board: Board, color: Color): Option[Position] =
    board.pieces.collectFirst {
      case (pos, Piece(c, King)) if c == color => pos
    }

  /** Is `square` attacked by any piece of `byColor`? */
  def isAttacked(board: Board, square: Position, byColor: Color): Boolean =
    piecesOf(board, byColor).exists { case (from, _) =>
      isLegalMove(board, from, square)
    }

  def isInCheck(board: Board, color: Color): Boolean =
    findKing(board, color) match {
      case None       => false
      case Some(king) => isAttacked(board, king, opponent(color))
    }

  val allSquares: List[Position] =
    (for {
      f <- ('a' to 'h').toList
      r <- (1 to 8).toList
    } yield Position(f, r))

  /** All moves for `color` that leave their own king safe. */
  def legalMoves(board: Board, color: Color): List[(Position, Position)] = {
    for {
      (from, _) <- piecesOf(board, color)
      to        <- allSquares
      if isLegalMove(board, from, to)
      next       = board.move(from, to)
      if !isInCheck(next, color)
    } yield (from, to)
  }

  // ---------- REPL ----------

  def parsePos(s: String): Option[Position] =
    s.trim.toLowerCase match {
      case e if e.length == 2 && e(0) >= 'a' && e(0) <= 'h' && e(1) >= '1' && e(1) <= '8' =>
        Some(Position(e(0), e(1).asDigit))
      case _ => None
    }

  def loop(board: Board, turn: Color): Unit = {
    println()
    println(board.render())

    val inCheck = isInCheck(board, turn)
    val moves   = legalMoves(board, turn)

    if (moves.isEmpty && inCheck) {
      println(s"♛ CHECKMATE! ${opponent(turn)} wins.")
      return
    }
    if (moves.isEmpty && !inCheck) {
      println("🤝 STALEMATE — draw.")
      return
    }

    if (inCheck) println(s"⚠️  ${turn}'s king is in CHECK!")
    println(s"${turn} to move. Enter move (e.g. e2 e4) or 'quit':")

    scala.io.StdIn.readLine() match {
      case null => println("Bye.")
      case line if line.trim.equalsIgnoreCase("quit") => println("Bye.")
      case line =>
        line.trim.split("\\s+").toList match {
          case from :: to :: Nil =>
            (parsePos(from), parsePos(to)) match {
              case (Some(f), Some(t)) =>
                val pieceOpt = board(f)
                if (pieceOpt.isEmpty) {
                  println(s"⚠️  No piece on $f.")
                  loop(board, turn)
                } else if (pieceOpt.get.color != turn) {
                  println(s"⚠️  That's not your piece.")
                  loop(board, turn)
                } else if (!isLegalMove(board, f, t)) {
                  println(s"⚠️  Illegal move for a ${pieceOpt.get.kind}.")
                  loop(board, turn)
                } else {
                  val next = board.move(f, t)
                  if (isInCheck(next, turn)) {
                    println(s"⚠️  That move leaves your king in check — illegal.")
                    loop(board, turn)
                  } else {
                    loop(next, opponent(turn))
                  }
                }
              case _ =>
                println("⚠️  Bad square. Use format like 'e2 e4'.")
                loop(board, turn)
            }
          case _ =>
            println("⚠️  Enter two squares separated by a space, e.g. 'e2 e4'.")
            loop(board, turn)
        }
    }
  }

  loop(Board.initial, White)
}

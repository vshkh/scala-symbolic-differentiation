sealed trait Expr
case class Const(value: BigInt) extends Expr
case class Var(name: String) extends Expr
case class Add(left: Expr, right: Expr) extends Expr
case class Sub(left: Expr, right: Expr) extends Expr
case class Mul(left: Expr, right: Expr) extends Expr
case class Div(left: Expr, right: Expr) extends Expr
case class Pow(base: Expr, exp: Expr) extends Expr
case class Neg(e: Expr) extends Expr

// First, we need to handle parsing, which is done in two parts:
// (1) Tokenizing to chunk the units into tokens.
// (2) Take the tokens and build a tree adhering to PEMDAS, order of operations.
object PolyParser {

  // Tokens
  private sealed trait Token
  private case class NumberTok(value: BigInt) extends Token
  private case class IdentTok(name: String) extends Token
  private case object PlusTok extends Token
  private case object MinusTok extends Token
  private case object TimesTok extends Token
  private case object DivTok extends Token
  private case object PowTok extends Token
  private case object LParenTok extends Token
  private case object RParenTok extends Token
  private case object EOFTok extends Token

  // Public entry point
  def parse(input: String): Expr = {
    val tokens = tokenize(input)
    val parser = new Parser(tokens)
    val expr = parser.parseExpr()
    parser.expectEOF()
    expr
  }

  // Tokenizer (working under the assumption that it's single-letter variables)
  private def tokenize(s: String): Vector[Token] = {
    val buf = scala.collection.mutable.ArrayBuffer.empty[Token]
    var i = 0

    def isDigit(c: Char) = c.isDigit
    def isLetter(c: Char) = c.isLetter
    def isSpace(c: Char) = c.isWhitespace

    while (i < s.length) {
      val c = s.charAt(i)
      if (isSpace(c)) {
        i += 1
      } else c match {
        case '+' => buf += PlusTok; i += 1
        case '-' => buf += MinusTok; i += 1
        case '*' => buf += TimesTok; i += 1
        case '/' => buf += DivTok; i += 1
        case '^' => buf += PowTok; i += 1
        case '(' => buf += LParenTok; i += 1
        case ')' => buf += RParenTok; i += 1

        // Integer literal
        case _ if isDigit(c) =>
          var j = i
          while (j < s.length && isDigit(s.charAt(j))) j += 1
          val num = BigInt(s.substring(i, j))
          buf += NumberTok(num)
          i = j

        // Single letter variable
        case _ if isLetter(c) =>
          buf += IdentTok(c.toString)
          i += 1

        case _ =>
          sys.error(s"Unexpected character '$c' in input")
      }
    }

    buf += EOFTok
    buf.toVector
  }

  // Recursive descent parser with precedence (PEMDAS)
  private final class Parser(tokens: Vector[Token]) {
    private var pos = 0

    private def current: Token = tokens(pos)

    private def consume(): Token = {
      val t = current
      pos += 1
      t
    }

    def expectEOF(): Unit = current match {
      case EOFTok => ()
      case _ => sys.error("Unexpected extra input at end")
    }

    def parseExpr(): Expr = {
      var left = parseTerm()
      var done = false
      while (!done) {
        current match {
          case PlusTok =>
            consume()
            val right = parseTerm()
            left = Add(left, right)
          case MinusTok =>
            consume()
            val right = parseTerm()
            left = Sub(left, right)
          case _ =>
            done = true
        }
      }
      left
    }

    private def parseTerm(): Expr = {
      var left = parsePower()
      var done = false
      while (!done) {
        current match {
          case TimesTok =>
            consume()
            val right = parsePower()
            left = Mul(left, right)
          case DivTok =>
            consume()
            val right = parsePower()
            left = Div(left, right)
          case _ =>
            done = true
        }
      }
      left
    }

    private def parsePower(): Expr = {
      val base = parseUnary()
      current match {
        case PowTok =>
          consume()
          val exp = parsePower()   // right associative
          Pow(base, exp)
        case _ =>
          base
      }
    }

    private def parseUnary(): Expr = {
      current match {
        case MinusTok =>
          consume()
          Neg(parseUnary())
        case _ =>
          parsePrimary()
      }
    }

    private def parsePrimary(): Expr = {
      current match {
        case NumberTok(n) =>
          consume()
          Const(n)
        case IdentTok(name) =>
          consume()
          Var(name)
        case LParenTok =>
          consume()
          val e = parseExpr()
          current match {
            case RParenTok =>
              consume()
              e
            case _ =>
              sys.error("Expected ')'")
          }
        case other =>
          sys.error(s"Unexpected token $other")
      }
    }
  }
}

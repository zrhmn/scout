package io.github.zrhmn.scout.linkedin

import cats.data.NonEmptyList

/** A Keywords expression in a LinkedIn jobs query: it can be a single Term e.g. "scala" or a compound expression e.g.
  * "scala AND java OR python" or a "scala AND NOT java AND \"distributed systems\"" etc.
  */
enum Keywords {
    case Term private (words: NonEmptyList[String])
    case And(left: Keywords, right: Keywords)
    case Or(left: Keywords, right: Keywords)
    case Not(expr: Keywords)

    @scala.annotation.targetName("op_and")
    inline def &(that: Keywords): Keywords         = this and that
    inline infix def and(that: Keywords): Keywords = And(this, that)

    @scala.annotation.targetName("op_or")
    inline def |(that: Keywords): Keywords        = this or that
    inline infix def or(that: Keywords): Keywords = Or(this, that)

    @scala.annotation.targetName("op_not")
    inline def unary_! : Keywords = this.not
    inline def not: Keywords      = Not(this)

    override def toString: String = {
        def render(k: Keywords): String = k match {
            case Term(words)      => if words.tail.isEmpty then words.head else words.toList.mkString("\"", " ", "\"")
            case And(left, right) => s"${enclose(left, 2)} AND ${enclose(right, 2)}"
            case Or(left, right)  => s"${enclose(left, 1)} OR ${enclose(right, 1)}"
            case Not(expr)        => s"NOT(${render(expr)})"
        }

        def enclose(k: Keywords, parent: Int) =
            if Keywords.precedence(k) < parent then s"(${render(k)})"
            else render(k)

        render(this)
    }
}

object Keywords {
    import cats.parse.Parser as P
    import cats.syntax.all.*

    /** Parses a keywords expression from a string into a Keywords AST.
      *
      * @param s
      *   the string to parse
      * @return
      *   Either the parsed Keywords object or a [[ParseError]]
      */
    def fromString(s: String) = {
        s.trim match {
            case "" => "empty string".asLeft
            case s  =>
                val parsed = parserComplete.parseAll(s) match {
                    case Right(result) => result.asRight
                    case Left(error)   => Term.parser.parseAll(s""""$s"""").leftMap(_ => error)
                }
                parsed.leftMap(_.describe)
        }
    }.leftMap { reason =>
        ParseError(s"Invalid keywords expression: $reason")
    }

    /** An error occurred while parsing a keywords expression. */
    case class ParseError(private val reason: String)
        extends Exception(s"Invalid keywords expression: '$reason'")

    extension (perr: P.Error) {

        /** A [[cats.parse.Parser.Error]] describes the error at low level, which can be unhelpful for end clients. This
          * extension method generates a more human-readable error message from the Parser.Error.
          */
        def describe: String = perr.expected.toList
            .collectFirst {
                case P.Expectation.FailWith(_, message) => message
            }
            .orElse {
                perr.input.flatMap(_.lift(perr.failedAtOffset)).map { c =>
                    s"contains illegal character '$c'"
                }
            }
            .getOrElse("unexpected end of input")
    }

    object Term {

        /** Parses a keywords term from a string into a [[Keywords.Term]] object. It supports quoted and unquoted terms.
          *
          * @param s
          *   the string to parse
          * @return
          *   Either the parsed [[Keywords.Term]] object or a [[ParseError]]
          */
        def fromString(s: String) = {
            s.trim match {
                case "" =>
                    "empty string".asLeft
                case s if s.exists(_.isWhitespace) && !s.startsWith("\"") =>
                    parser.parseAll(s""""$s"""").leftMap(_.describe)
                case s =>
                    parser.parseAll(s).leftMap(_.describe)
            }
        }.leftMap { reason =>
            ParseError(s"Invalid keywords term: $reason")
        }

        /** Set of reserved words that cannot be in a term. */
        private val reserved = Set("and", "or", "not")

        /** Predicate for charaacters valid in a term. */
        private[Keywords] def isTermChar(c: Char) =
            !c.isControl && !"!\"&(),:;?|".contains(c)

        /** Parser for a single word in a term. A term may be multiple words separate by whitespace. When terms contain
          * multiple words, they must be enclosed in quotes.
          */
        private val word = P.charsWhile(c => isTermChar(c) && !c.isWhitespace)
            .flatMap { w =>
                if reserved(w.toLowerCase) then P.failWith(s"contains reserved word '$w'")
                else P.pure(w)
            }

        /** Parser for a term consisting of multiple words. */
        private val words = (word ~ (spaces.soft *> word).rep0).map { (head, tail) =>
            NonEmptyList(head, tail)
        }

        /** Parser for an unquoted term consising of a single word. */
        private val unquoted = word.map(NonEmptyList.one)

        /** Parser for a quoted term consisting of multiple words. */
        private val quoted = P.char('"') *> spaces.? *>
            (words | P.failWith("a quoted term must not be empty")) <*
            spaces.? <* P.char('"')

        /** Parser for a term. */
        private[Keywords] val parser = (quoted | unquoted).map(new Term(_))
    }

    /** Parser for eliding whitespace. */
    private val spaces = P.charsWhile(_.isWhitespace).void

    /** Parser for a keywords expression. An expression is a tree of [[Keywords]] nodes, connected by reserved words
      * "and", "or", and "not", possibly enclosed in parentheses.
      */
    private val parser = P.recursive[Keywords] { expr =>
        def keyword(kw: String) = (spaces.? *> P.ignoreCase(kw) <* (spaces | P.peek(P.char('(')))).backtrack
        val parens              = P.char('(') *> spaces.? *> expr <* spaces.? <* P.char(')')
        val atom                = parens | Term.parser
        val notExpr = ((P.ignoreCase("not") *> (spaces | P.peek(P.char('(')))).backtrack *> atom).map(Not(_)) | atom
        val andExpr = notExpr.repSep(keyword("and")).map(_.reduceLeft(And(_, _)))
        val orExpr  = andExpr.repSep(keyword("or")).map(_.reduceLeft(Or(_, _)))

        orExpr
    }

    /** Once the parser has parsed a valid expression, it will attempt to consume any remaining input. If the input is
      * not whitespace, it will fail with an "unexpected" error.
      */
    private val unexpected = P.charsWhile(c => Term.isTermChar(c) && !c.isWhitespace)
        .flatMap { token =>
            P.failWith(s"unexpected '$token'")
        }

    /** Parser for a complete keywords expression. It consumes the entire input and ensures that the input is either
      * whitespace or the end of the input.
      */
    private val parserComplete = parser <* spaces.? <* (P.end | unexpected)

    /** Gives the precedence index of a [[Keywords]] node. The precedence index is used mainly to determine when to
      * enclose sub-expressions in parentheses.
      */
    private def precedence(k: Keywords): Int = k match {
        case Or(_, _)  => 1
        case And(_, _) => 2
        case Not(_)    => 3
        case Term(_)   => 4
    }
}

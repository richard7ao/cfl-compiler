// CW3
//=====
//
// The main idea is to extend the parser form the lectures 
// (which processes strings) to a parser that processes
// tokens. For this you need to use the lexer from CW2 and
// possibly adjust the lexing regular expressions accordingly.

import $file.cw02, cw02._
// parser combinators

case class ~[+A, +B](x: A, y: B)


type IsSeq[I] = I => Seq[_]

abstract class Parser[I, T](using is: IsSeq[I])  {
  def parse(in: I): Set[(T, I)]  

  def parse_all(in: I) : Set[T] =
    for ((hd, tl) <- parse(in); 
        if is(tl).isEmpty) yield hd
}

// parser combinators


// alternative parser
class AltParser[I : IsSeq, T](p: => Parser[I, T], 
                              q: => Parser[I, T]) extends Parser[I, T] {
  def parse(in: I) = p.parse(in) ++ q.parse(in)   
}

// sequence parser
class SeqParser[I : IsSeq, T, S](p: => Parser[I, T], 
                                 q: => Parser[I, S]) extends Parser[I, ~[T, S]] {
  def parse(in: I) = 
    for ((hd1, tl1) <- p.parse(in); 
         (hd2, tl2) <- q.parse(tl1)) yield (new ~(hd1, hd2), tl2)
}

// map parser
class MapParser[I : IsSeq, T, S](p: => Parser[I, T], 
                         f: T => S) extends Parser[I, S] {
  def parse(in: I) = for ((hd, tl) <- p.parse(in)) yield (f(hd), tl)
}


// some convenient syntax for parser combinators
extension [I: IsSeq, T](p: Parser[I, T]) {
  def ||(q : => Parser[I, T]) = new AltParser[I, T](p, q)
  def ~[S] (q : => Parser[I, S]) = new SeqParser[I, T, S](p, q)
  def map[S](f: => T => S) = new MapParser[I, T, S](p, f)
}


// atomic parser for identifiers (variable names)
case object IdParser extends Parser[List[Token], String] {
  def parse(ls : List[Token]) = ls match {
    case T_ID(head) :: tail =>  Set((head,tail))
    case _ => Set()
  }
}


// atomic parser for numbers (transformed into Ints)
case object NumParser extends Parser[List[Token], Int] {
    def parse(ls : List[Token]) = ls match {
    case T_NUM(head) :: tail =>  Set((head,tail))
    case _ => Set()
  }
}

case class ListParser(s: Token) extends Parser[List[Token], Token] {
  def parse(ls: List[Token]): Set[(Token, List[Token])] = {
    ls match {
      case head :: tail =>if(head == s) Set((head, tail)) else Set()
      case _ => Set()
    }
  }
}


case object StrParser extends Parser[List[Token], String] {
  def parse(ls: List[Token]) = {
     ls match {
      case T_STRING(head) :: tail => Set((head, tail)) 
      case _ => Set()
    }
  }
}

// Abstract Syntax Trees
abstract class Stmt
abstract class AExp
abstract class BExp

type Block = List[Stmt]

case object Skip extends Stmt
case class If(a: BExp, bl1: Block, bl2: Block) extends Stmt
case class While(b: BExp, bl: Block) extends Stmt
case class Assign(s: String, a: AExp) extends Stmt
case class Read(s: String) extends Stmt
case class WriteId(s: String) extends Stmt  // for printing values of variables
case class WriteString(s: String) extends Stmt  // for printing words
case class For(id: String, from: AExp, to: AExp, body: Block) extends Stmt
case object Break extends Stmt


case class Var(s: String) extends AExp
case class Num(i: Int) extends AExp
case class Aop(o: String, a1: AExp, a2: AExp) extends AExp

case object True extends BExp
case object False extends BExp
case class Bop(o: String, a1: AExp, a2: AExp) extends BExp
case class Lop(o: String, b1: BExp, b2: BExp) extends BExp
                    // for logical operations: and, or


// arithmetic expressions
lazy val AExp: Parser[List[Token], AExp] = 
  (Te ~ ListParser(T_OP("+")) ~ AExp).map[AExp]{ case x ~ _ ~ z => Aop("+", x, z) } ||
  (Te ~ ListParser(T_OP("-")) ~ AExp).map[AExp]{ case x ~ _ ~ z => Aop("-", x, z) } || Te
lazy val Te: Parser[List[Token], AExp] = 
  (Fa ~ ListParser(T_OP("*")) ~ Te).map[AExp]{ case x ~ _ ~ z => Aop("*", x, z) } || 
  (Fa ~ ListParser(T_OP("/")) ~ Te).map[AExp]{ case x ~ _ ~ z => Aop("/", x, z) } ||
  (Fa ~ ListParser(T_OP("%")) ~ Te).map[AExp]{ case x ~ _ ~ z => Aop("%", x, z) } || Fa  
lazy val Fa: Parser[List[Token], AExp] = 
   (ListParser(T_PAREN("(")) ~ AExp ~ ListParser(T_PAREN(")"))).map{ case _ ~ y ~ _ => y } || 
   IdParser.map(Var(_)) || 
   NumParser.map(Num(_))



// boolean expressions with some simple nesting
lazy val BExp: Parser[List[Token], BExp] = 
   (AExp ~ ListParser(T_OP("==")) ~ AExp).map[BExp]{ case x ~ _ ~ z => Bop("==", x, z) } || 
   (AExp ~ ListParser(T_OP("!=")) ~ AExp).map[BExp]{ case x ~ _ ~ z => Bop("!=", x, z) } || 
   (AExp ~ ListParser(T_OP(">=")) ~ AExp).map[BExp]{ case x ~ _ ~ z => Bop(">=", x, z) } || 
   (AExp ~ ListParser(T_OP("<=")) ~ AExp).map[BExp]{ case x ~ _ ~ z => Bop("<=", x, z) } || 
   (AExp ~ ListParser(T_OP("<")) ~ AExp).map[BExp]{ case x ~ _ ~ z => Bop("<", x, z) } || 
   (AExp ~ ListParser(T_OP(">")) ~ AExp).map[BExp]{ case x ~ _ ~ z => Bop(">", x, z) } ||
   (ListParser(T_PAREN("("))~ BExp ~ ListParser(T_PAREN(")")) ~ ListParser(T_OP("&&")) ~ BExp).map[BExp]{ case _ ~ y ~ _ ~ _ ~ v => Lop("and", y, v) } ||
   (ListParser(T_PAREN("("))~ BExp ~ ListParser(T_PAREN(")")) ~ ListParser(T_OP("and")) ~ BExp).map[BExp]{ case _ ~ y ~ _ ~ _ ~ v => Lop("and", y, v) } ||
   (ListParser(T_PAREN("("))~ BExp ~ ListParser(T_PAREN(")")) ~ ListParser(T_OP("or")) ~ BExp).map[BExp]{ case _ ~ y ~ _ ~ _ ~ v => Lop("or", y, v) } ||
   (ListParser(T_PAREN("(")) ~ BExp ~ ListParser(T_PAREN(")")) ~ ListParser(T_OP("||")) ~ BExp).map[BExp]{ case _ ~ y ~ _ ~ _ ~ v => Lop("or", y, v) } ||
   (ListParser(T_KEYWORD("true")).map[BExp]{ _ => True }) || 
   (ListParser(T_KEYWORD("false")).map[BExp]{ _ => False }) ||
   (ListParser(T_PAREN("(")) ~ BExp ~ ListParser(T_PAREN(")"))).map[BExp]{ case _ ~ x ~ _ => x }

// a single statement 
lazy val Stmt: Parser[List[Token], Stmt] =
  ((ListParser(T_KEYWORD("skip")).map[Stmt]{_ => Skip }) ||
   (IdParser ~ ListParser(T_OP(":=")) ~ AExp).map[Stmt]{ case x ~ _ ~ z => Assign(x, z) } ||
   (ListParser(T_KEYWORD("write"))~ ListParser(T_PAREN("("))  ~ IdParser ~ ListParser(T_PAREN(")"))).map[Stmt]{ case _ ~ _ ~ y ~ _ => WriteId(y) } ||
   (ListParser(T_KEYWORD("write"))~ ListParser(T_PAREN("("))  ~ StrParser ~ ListParser(T_PAREN(")"))).map[Stmt]{ case _ ~ _ ~ y ~ _ => WriteString(y) } ||
   (ListParser(T_KEYWORD("write"))  ~ IdParser ).map[Stmt]{ case _ ~  y => WriteId(y) } ||
   (ListParser(T_KEYWORD("write"))  ~ StrParser ).map[Stmt]{ case _ ~  y  => WriteString(y) } ||
   (ListParser(T_KEYWORD("if")) ~ BExp ~ ListParser(T_KEYWORD("then")) ~ Block ~ ListParser(T_KEYWORD("else")) ~ Block)
     .map[Stmt]{ case _ ~ y ~ _ ~ u ~ _ ~ w => If(y, u, w) } ||
   (ListParser(T_KEYWORD("while")) ~ BExp ~ ListParser(T_KEYWORD("do")) ~ Block).map[Stmt]{ case _ ~ y ~ _ ~ w => While(y, w) } ||
   (ListParser(T_KEYWORD("read"))~ ListParser(T_PAREN("("))  ~ IdParser ~ ListParser(T_PAREN(")"))).map[Stmt]{ case _ ~ _ ~ y ~ _ => Read(y)} ||
   (ListParser(T_KEYWORD("read"))~ IdParser).map[Stmt]{ case _ ~ y  => Read(y) } ||
   (ListParser(T_KEYWORD("for")) ~ IdParser ~ ListParser(T_OP(":=")) ~ AExp ~ ListParser(T_KEYWORD("upto")) ~ AExp ~ ListParser(T_KEYWORD("do")) ~ Block)
    .map[Stmt]{ case _ ~ id ~ _ ~ from ~ _ ~ to ~ _ ~ body => For(id, from, to, body)} ||
   (ListParser(T_KEYWORD("for")) ~ IdParser ~ ListParser(T_OP(":=")) ~ AExp ~ ListParser(T_KEYWORD("to")) ~ AExp ~ ListParser(T_KEYWORD("do")) ~ Block)
    .map[Stmt]{ case _ ~ id ~ _ ~ from ~ _ ~ to ~ _ ~ body => For(id, from, to, body)} ||
    ListParser(T_KEYWORD("break")).map[Stmt] { _ => Break }
)   


 
// statements
lazy val Stmts: Parser[List[Token], Block] =
  (Stmt ~ ListParser(T_SEMI) ~ Stmts).map[Block]{ case x ~ _ ~ z => x :: z } ||
  (Stmt.map[Block]{ s => List(s) })

// blocks (enclosed in curly braces)
lazy val Block: Parser[List[Token], Block] =
  ((ListParser(T_PAREN("{")) ~ Stmts ~ ListParser(T_PAREN("}"))).map{ case _ ~ y ~ _ => y } || 
   (Stmt.map(s => List(s))))

// Interpreter
//=============

// Import needed to take int as input from the user
import scala.io.StdIn.readInt

type Env = Map[String, Int]

def eval_aexp(a: AExp, env: Env) : Int = a match {
  case Num(i) => i
  case Var(s) => env(s)
  case Aop("+", a1, a2) => eval_aexp(a1, env) + eval_aexp(a2, env)
  case Aop("-", a1, a2) => eval_aexp(a1, env) - eval_aexp(a2, env)
  case Aop("*", a1, a2) => eval_aexp(a1, env) * eval_aexp(a2, env)
  case Aop("/", a1, a2) => eval_aexp(a1, env) / eval_aexp(a2, env)
  case Aop("%", a1, a2) => eval_aexp(a1, env) % eval_aexp(a2, env)
}

def eval_bexp(b: BExp, env: Env) : Boolean = b match {
  case True => true
  case False => false
  case Bop("==", a1, a2) => eval_aexp(a1, env) == eval_aexp(a2, env)
  case Bop("!=", a1, a2) => !(eval_aexp(a1, env) == eval_aexp(a2, env))
  case Bop(">", a1, a2) => eval_aexp(a1, env) > eval_aexp(a2, env)
  case Bop("<", a1, a2) => eval_aexp(a1, env) < eval_aexp(a2, env)
  case Bop(">=", a1, a2) => eval_aexp(a1, env) >= eval_aexp(a2, env)
  case Bop("<=", a1, a2) => eval_aexp(a1, env) <= eval_aexp(a2, env)
  case Lop("and", b1, b2) => eval_bexp(b1, env) && eval_bexp(b2, env)
  case Lop("or", b1, b2) => eval_bexp(b1, env) || eval_bexp(b2, env)
}

def eval_stmt(s: Stmt, env: Env) : Env = s match {
  case Skip => env
  case Assign(x, a) => env + (x -> eval_aexp(a, env))
  case If(b, bl1, bl2) => if (eval_bexp(b, env)) eval_bl(bl1, env) else eval_bl(bl2, env) 
  case While(b, bl) => 
    if (eval_bexp(b, env)) eval_stmt(While(b, bl), eval_bl(bl, env))
    else env
  case WriteId(x) => {print(env(x)) ; env}  
  case WriteString(x) =>{print(x.substring(1, x.length-1).replace(("\\n"),"\n") ) ; env}  
  case Read(x) => env + (x -> readInt())  
  case For(id, from, to, body) =>
    val startValue = eval_aexp(from, env)
    val endValue = eval_aexp(to, env)
    
    def loop(currentEnv: Env, currentVal: Int): Env = {
      if (currentVal <= endValue) {
        val updatedEnv = eval_bl(body, currentEnv + (id -> currentVal))
        loop(updatedEnv, currentVal + 1)
      } else {
        currentEnv
      }
    }

    loop(env, startValue)

}

def eval_bl(bl: Block, env: Env) : Env = bl match {
  case Nil => env
  case s::bl => eval_bl(bl, eval_stmt(s, env))
}

def eval(bl: Block) : Env = eval_bl(bl, Map())

// parse + evaluate fib program; then lookup what is
// stored under the variable "result" 
// println(eval(Stmts.parse_all(fib).head)("result"))



// sample output for primes.while
/*
2
3
5
7
11
13
17
19
23
29
31
37
41
43
47
53
59
61
67
71
73
79
83
89
97
Map(end -> 100, n -> 100, f -> 4, tmp -> 1)
*/

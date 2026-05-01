// Compiler for the JVM
//====================== 

import $file.cw02, cw02._
import $file.cw03, cw03._


// fresh variables
var counter = -1

def Fresh(x: String) = {
  counter += 1
  x ++ "_" ++ counter.toString()
}

var forCounter = -1
def freshFor() = {
  forCounter += 1
  forCounter
}
// for JVM instructions and labels
extension (sc: StringContext) {
    def i(args: Any*): String = "   " ++ sc.s(args:_*) ++ "\n"
    def l(args: Any*): String = sc.s(args:_*) ++ ":\n"
}

// compiler headers needed for the JVM
// (contains a method for write)
val beginning = """
.class public XXX.XXX
.super java/lang/Object

.method public static write(I)V
    .limit locals 1
    .limit stack 2
    getstatic java/lang/System/out Ljava/io/PrintStream;
    iload 0
    invokevirtual java/io/PrintStream/print(I)V
    return
.end method

.method public static writes(Ljava/lang/String;)V
    .limit locals 1
    .limit stack 2
    getstatic java/lang/System/out Ljava/io/PrintStream;
    aload 0
    invokevirtual java/io/PrintStream/print(Ljava/lang/String;)V
    return
.end method

.method public static read()I
  .limit locals 10
  .limit stack 10

  ldc 0
  istore 1 ; this will hold our final integer
Label1:
  getstatic java/lang/System/in Ljava/io/InputStream;
  invokevirtual java/io/InputStream/read()I
  istore 2
  iload 2
  ldc 10 ; test for the newline delimiter for Unix
  isub
  ifeq Label2
  iload 2
  ldc 13 ; test for the carriage - return in Windows
  isub
  ifeq Label2
  iload 2
  ldc 32 ; the space delimiter
  isub
  ifeq Label2
  iload 2
  ldc 48 ; we have our digit in ASCII, have to subtract it from 48
  isub
  ldc 10
  iload 1
  imul
  iadd
  istore 1
  goto Label1
Label2:
  ; when we come here we have our integer computed
  ; in local variable 1
  iload 1
  ireturn
.end method

.method public static main([Ljava/lang/String;)V
   .limit locals 200
   .limit stack 200

; COMPILED CODE STARTS


"""
val ending = """
; COMPILED CODE ENDS
   return

.end method
"""
// environment where variables are stored


type Env = Map[String, Int]

// you can make changes to the arguments of the compile_*
// functions, but compile needs to take a block and a
// class_name as argument, and produce the j-file as 
// string.
def compile_op(op: String): String = op match {
  case "+" => i"iadd"
  case "-" => i"isub"
  case "*" => i"imul"
  case "/" => i"idiv"
  case "%" => i"irem"
}

def compile_aexp(a: AExp, env : Env) : String = a match {
  case Num(i) => i"ldc $i"
  case Var(s) => i"iload ${env(s)} \t\t; $s"
  case Aop(op, a1, a2) => 
    compile_aexp(a1, env) ++ compile_aexp(a2, env) ++ compile_op(op)
}

def compile_bexp(b: BExp, env : Env, jmp: String) : String = b match {
  case True => ""
  case False => i"goto $jmp"
  case Bop("==", a1, a2) => 
    compile_aexp(a1, env) ++ compile_aexp(a2, env) ++ i"if_icmpne $jmp"
  case Bop("!=", a1, a2) => 
    compile_aexp(a1, env) ++ compile_aexp(a2, env) ++ i"if_icmpeq $jmp"
  case Bop("<", a1, a2) => 
    compile_aexp(a1, env) ++ compile_aexp(a2, env) ++ i"if_icmpge $jmp"
  case Bop(">", a1, a2) => 
    compile_aexp(a1, env) ++ compile_aexp(a2, env) ++ i"if_icmpge $jmp"
  case Bop("<=", a1, a2) =>
    compile_aexp(a1, env) ++ compile_aexp(a2, env) ++ i"if_icmpgt $jmp"
  case Bop(">=", a1, a2) =>
    compile_aexp(a1, env) ++ compile_aexp(a2, env) ++ i"if_icmplt $jmp"
  case Lop("and", b1, b2) =>
    val and_true = Fresh("And_true")
    val and_false = Fresh("And_false")
    compile_bexp(b1, env, and_false) ++ 
      compile_bexp(b2, env, jmp) ++
      l"$and_false"
  case Lop("or", b1, b2) =>
    val or_true = Fresh("Or_true")
    val or_false = Fresh("Or_false")
    compile_bexp(b1, env, or_true) ++ 
      compile_bexp(b2, env, jmp) ++
      l"$or_true"
}

 
  
def compile_stmt(s: Stmt, env: Env, breakLabel: Option[String] = None) : (String, Env) = s match {
  case Skip => ("", env)
  case Assign(x, a) => {
    val index = env.getOrElse(x, env.keys.size)
    (compile_aexp(a, env) ++ i"istore $index \t\t; $x", env + (x -> index))
  } 
  case Break => breakLabel match {
    case Some(label) => (i"goto $label", env)
    case None => (i"return", env)
  }
 
  case If(b, bl1, bl2) => {
    val if_else = Fresh("If_else")
    val if_end = Fresh("If_end")
    val (instrs1, env1) = compile_block(bl1, env, breakLabel)
    val (instrs2, env2) = compile_block(bl2, env1, breakLabel)
    (compile_bexp(b, env, if_else) ++
     instrs1 ++
     i"goto $if_end" ++
     l"$if_else" ++
     instrs2 ++
     l"$if_end", env2)
  }
  case While(b, bl) => {
    val loop_begin = Fresh("Loop_begin")
    val loop_end = Fresh("Loop_end")
    val (instrs1, env1) = compile_block(bl, env, Some(loop_end))
    (l"$loop_begin" ++
     compile_bexp(b, env, loop_end) ++
     instrs1 ++
     i"goto $loop_begin" ++
     l"$loop_end", env1)
  }
  
 
  case For(id, from, to, body) => {
  val loop_start = Fresh("Loop_start")
  val loop_end = Fresh("Loop_end")
  val fromInstr = compile_aexp(from, env)
  val toInstr = compile_aexp(to, env)
  val currentIndex = env.getOrElse(id, env.keys.size)
  val newIndex = freshFor()
  val (bodyInstr, env1) = compile_block(body, env + (id-> (newIndex)), Some(loop_end)) 
  (
    fromInstr ++
    i"istore $newIndex" ++ 
    l"$loop_start" ++
    i"iload $newIndex" ++ toInstr ++ 
    i"if_icmpgt $loop_end" ++
    bodyInstr++
    i"iload $newIndex" ++ i"iconst_1" ++ i"iadd" ++ i"istore $newIndex" ++ 
    i"goto $loop_start" ++
    l"$loop_end", env1
  )}


  case WriteString(s) =>
    (i"ldc $s" ++
      i"invokestatic XXX/XXX/writes(Ljava/lang/String;)V", env)

  case Read(x) =>
    val index = env.getOrElse(x, env.keys.size)
    (i"invokestatic XXX/XXX/read()I" ++ // Assuming read() returns an integer
      i"istore $index \t\t; $x", env + (x -> index))
  case WriteId(x) =>
    (i"iload ${env(x)} \t\t; $x" ++
      i"invokestatic XXX/XXX/write(I)V", env)

}

def compile_block(bl: Block, env: Env, breakLabel: Option[String] = None) : (String, Env) = bl match {
  case Nil => ("", env)
  case s::bl => {
    val (instrs1, env1) = compile_stmt(s, env, breakLabel)
    val (instrs2, env2) = compile_block(bl, env1, breakLabel)
    (instrs1 ++ instrs2, env2)
  }
}
 
 
def compile(bl: Block, class_name: String) : String = {
  val instructions = compile_block(bl, Map.empty)._1
  (beginning ++ instructions ++ ending).replaceAllLiterally("XXX", class_name)
}

// Fibonacci numbers as a bare-bone test-case
val fib_test = 
  List(
    Assign("result", Num(0)), // result := 0;
    For("i", Num(1), Num(5), // for i := 1 to 5 do
      List(
        Assign("result", Aop("+", Var("result"), Var("i"))) // result := result + i;
      )
    ),
    WriteId("result") // write result
  )

// prints out the JVM instructions
@main
def test() = 
  println(compile(fib_test, "fib"))



// compiling and running .j-files
//
// JVM files can be assembled with 
//
//    java -jar jasmin.jar fib.j
//
// and started with
//
//    java fib/fib"


def run(bl: Block, class_name: String) = {
    val code = compile(bl, class_name)
    os.write.over(os.pwd / s"$class_name.j", code)
    os.proc("java", "-jar", "jasmin.jar", s"$class_name.j").call()
    os.proc("java", s"$class_name/$class_name").call(stdout = os.Inherit, stdin = os.Inherit)
    ()
}


@main
def test2() =
  println(compile(Stmts.parse_all(tokenise(os.read(os.pwd / "primes.while"))).head,"adwasd"))

@main
def test3() =
  println(run(Stmts.parse_all(tokenise(os.read(os.pwd / "forloop2.while"))).head,"adwasd"))



/* Jasmin code for reading an integer

.method public static read()I 
    .limit locals 10 
    .limit stack 10

    ldc 0 
    istore 1  ; this will hold our final integer 
Label1: 
    getstatic java/lang/System/in Ljava/io/InputStream; 
    invokevirtual java/io/InputStream/read()I 
    istore 2 
    iload 2 
    ldc 10   ; the newline delimiter 
    isub 
    ifeq Label2 
    iload 2 
    ldc 32   ; the space delimiter 
    isub 
    ifeq Label2

    iload 2 
    ldc 48   ; we have our digit in ASCII, have to subtract it from 48 
    isub 
    ldc 10 
    iload 1 
    imul 
    iadd 
    istore 1 
    goto Label1 
Label2: 
    ; when we come here we have our integer computed in local variable 1 
    iload 1 
    ireturn 
.end method

*/

import java.io.{File, PrintWriter}
import scala.annotation.tailrec
import scala.io.Source
import scala.sys.process.*
import scala.util.{Try, Using}

private enum Stop {
  case Done
  case Failed(errors: List[String])
}

private type Step[A] = Either[Stop, A]

private case class Config(
  inputPath: String = "",
  tokensOut: Option[String] = None,
  astOut:    Option[String] = None,
  llvmOut:   Option[String] = None
)

private val usage =
  """Usage: splc -t <tokens_out> -a <ast_out> -o <llvm_out> <input>
    |REPL: splc""".stripMargin

@main def main(args: String*): Unit = {
  if (args.isEmpty) {
    REPL.start()
  } else if (args.contains("--help")) {
    println(usage)
  } else {
    val result = for {
      cfg <- parseArgs(args.toList)
      _   <- compile(cfg)
    } yield ()

    result match {
      case Right(()) | Left(Stop.Done) => ()
      case Left(Stop.Failed(errors)) =>
        errors.foreach(System.err.println)
        sys.exit(1)
    }
  }
}

private def compile(cfg: Config): Step[Unit] = {
  val onlyLex = cfg.tokensOut.isDefined && cfg.astOut.isEmpty && cfg.llvmOut.isEmpty

  for {
    source           <- readFile(cfg.inputPath)
    tokens            = Lexer.lexing(LazyList.from(source), 1, 1, Nil)
    _                <- writeOpt(cfg.tokensOut, tokens.mkString("[\n", ",\n", "\n]"))
    _                <- stopIf(onlyLex, checkOnStop = lexerErrors(tokens))

    (ast, parseErrs)  = Parser.parseProgram(tokens)
    _                <- writeOpt(cfg.astOut, AstSerializer.toJson(ast))
    _                <- checkErrors(if (parseErrs.nonEmpty) parseErrs else lexerErrors(tokens))

    typedAst         <- AstAnalyzer.analyzeProgram(ast).left.map(Stop.Failed(_))
    llvmOut          <- cfg.llvmOut.toRight(Stop.Done)

    _                <- emitOutput(typedAst, llvmOut)
  } yield ()
}

// ------------ UTILITIES ------------

private def stopIf(cond: Boolean, checkOnStop: => List[String] = Nil): Step[Unit] =
  if (!cond) Right(())
  else {
    val errors = checkOnStop
    if (errors.nonEmpty) Left(Stop.Failed(errors))
    else Left(Stop.Done)
  }

private def checkErrors(errors: List[String]): Step[Unit] =
  Either.cond(errors.isEmpty, (), Stop.Failed(errors))

private def parseArgs(args: List[String]): Step[Config] = {
  @tailrec
  def loop(rest: List[String], cfg: Config): Step[Config] = rest match {
    case Nil => Either.cond(cfg.inputPath.nonEmpty, cfg, Stop.Failed(List("Error: missing input file", usage)))
    case "-t" :: path :: tail => loop(tail, cfg.copy(tokensOut = Some(path)))
    case "-a" :: path :: tail => loop(tail, cfg.copy(astOut = Some(path)))
    case "-o" :: path :: tail => loop(tail, cfg.copy(llvmOut = Some(path)))
    case "-g" :: _ :: tail    => loop(tail, cfg)
    case (opt @ ("-t" | "-a" | "-o" | "-g")) :: Nil =>
      Left(Stop.Failed(List(s"Error: missing argument for option '$opt'")))
    case unknown :: _ if unknown.startsWith("-") =>
      Left(Stop.Failed(List(s"Error: unknown option '$unknown'")))
    case path :: tail =>
      loop(tail, cfg.copy(inputPath = path))
  }

  loop(args, Config())
}

private def emitOutput(ast: List[TypedTopDecl], out: String): Step[Unit] = {
  val llvmIR = IRGenerator.codeGenProgram(ast)
  if (out.endsWith(".ll")) writeFile(out, llvmIR)
  else compileToBinary(llvmIR, out)
}

private def compileToBinary(llvmIR: String, outputPath: String): Step[Unit] = {
  val run = Try {
    val tmpFile = File.createTempFile("prog", ".ll")
    tmpFile.deleteOnExit()
    Using.resource(PrintWriter(tmpFile))(_.write(llvmIR))

    val projectRoot = File(IRGenerator.getClass.getProtectionDomain.getCodeSource.getLocation.toURI).getParentFile.getParentFile
    val runtimeLibDir = File(projectRoot, "libruntime/build").getAbsolutePath

    Seq(
      "clang",
      "-Wno-override-module",
      tmpFile.getAbsolutePath,
      s"-L$runtimeLibDir",
      "-lsplruntime",
      "-o",
      outputPath
    ).!
  }

  run.toEither.left
    .map(e => Stop.Failed(List(s"Compilation failed: ${e.getMessage}")))
    .flatMap(code => Either.cond(code == 0, (), Stop.Failed(List("LLVM IR compilation error"))))
}

private def lexerErrors(tokens: List[Token]): List[String] =
  tokens.collect { case Token.ErrorTok(msg, l, c) => s"Lexer error at $l:$c: $msg" }

private def readFile(path: String): Step[String] =
  Using(Source.fromFile(path))(_.mkString)
    .toEither.left.map(e => Stop.Failed(List(s"Error reading file '$path': ${e.getMessage}")))

private def writeFile(path: String, content: String): Step[Unit] =
  Using(PrintWriter(File(path)))(_.write(content))
    .toEither.left.map(e => Stop.Failed(List(s"Error writing file '$path': ${e.getMessage}")))

private def writeOpt(pathOpt: Option[String], content: => String): Step[Unit] = pathOpt match {
    case Some(path) => writeFile(path, content)
    case None       => Right(())
}

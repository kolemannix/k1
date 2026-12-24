use std::path::{Path, PathBuf};
use std::process::ExitCode;

use k1::compiler;
use k1::compiler::{Command, CompileProgramError, CompileRequest, HOST_TARGET, Target, ToolFlags};
use k1::parse;
use log::info;

fn main() -> anyhow::Result<ExitCode> {
    let l = Box::leak(Box::new(
        env_logger::Builder::from_env(env_logger::Env::default().default_filter_or("info"))
            .format_timestamp(None)
            .build(),
    ));
    let max_level = l.filter();
    log::set_logger(l).unwrap();
    log::set_max_level(max_level);
    let (request, program_args) = match parse_cli() {
        Ok(Cli::Compile(request, program_args)) => (request, program_args),
        Ok(Cli::Parse(path)) => return Ok(parse_file(&path)),
        Ok(Cli::Clean(path)) => {
            return Ok(match compiler::clean_module(&path) {
                Ok(()) => ExitCode::SUCCESS,
                Err(e) => {
                    eprintln!("k1: {e}");
                    ExitCode::FAILURE
                }
            });
        }
        Err(e) => {
            eprintln!("k1: {e}\nRun `k1 --help` for usage");
            return Ok(ExitCode::FAILURE);
        }
    };
    let static_tests = request.tests.static_tests;
    let mut program = match compiler::compile_program(request) {
        Ok(program) => program,
        Err(CompileProgramError::TyperFailure(program)) => {
            compiler::report_trace(&program);
            eprintln!("{}", program.failure_summary());
            return Ok(ExitCode::FAILURE);
        }
        Err(CompileProgramError::Build(message)) => {
            eprintln!("{message}");
            return Ok(ExitCode::FAILURE);
        }
    };
    let command = program.config.command;
    if !command.codegens() {
        compiler::report_trace(&program);
    }
    if command == Command::Server {
        use std::sync::{Arc, Mutex};
        k1::server::serve(Arc::new(Mutex::new(Some(Box::new(program)))));
        return Ok(ExitCode::SUCCESS);
    }
    let static_ok = !static_tests || compiler::report_static_tests(&program);
    if !command.codegens() {
        // Setup runs as a module-load gate, so a successful compile means setup ran.
        // In release builds, just exit fast
        let exit_code = if static_ok { 0 } else { 1 };
        if cfg!(debug_assertions) {
            return Ok(ExitCode::from(exit_code));
        } else {
            std::process::exit(exit_code.into())
        }
    };
    if command == Command::Run && !program.plan.is_executable() {
        eprintln!(
            "{} is a library module; run requires an executable module",
            program.program_name()
        );
        return Ok(ExitCode::FAILURE);
    }
    let llvm_ctx = inkwell::context::Context::create();
    let codegen_result = compiler::codegen_module(&llvm_ctx, &mut program);
    compiler::report_trace(&program);
    let success = match codegen_result {
        Ok(()) => match command {
            Command::Build => true,
            Command::Run => {
                info!("run executable: {}", program.program_name());
                let exit_code = compiler::run_compiled_program(
                    &program.ast.idents,
                    program.plan.config.target,
                    program.config.out_dir,
                    program.config.home_dir,
                    program.program_name(),
                    false,
                    &program_args,
                );
                exit_code == Some(0)
            }
            Command::Test => {
                info!("test executable: {}", program.program_name());
                let exit_code = compiler::run_compiled_program(
                    &program.ast.idents,
                    program.plan.config.target,
                    program.config.out_dir,
                    program.config.home_dir,
                    program.program_name(),
                    true,
                    &[],
                );
                static_ok && exit_code == Some(0)
            }
            Command::Check | Command::Server | Command::Setup { .. } => {
                unreachable!("only build, run and test codegen")
            }
        },
        Err(err) => {
            eprintln!("Codegen error: {err}");
            false
        }
    };
    if !cfg!(debug_assertions) {
        std::process::exit(if success { 0 } else { 1 })
    }
    Ok(if success { ExitCode::SUCCESS } else { ExitCode::FAILURE })
}

fn parse_file(path: &Path) -> ExitCode {
    let content = match std::fs::read_to_string(path) {
        Ok(content) => content,
        Err(e) => {
            eprintln!("k1: cannot read {}: {e}", path.display());
            return ExitCode::FAILURE;
        }
    };
    let (ast, lexed) = parse::parse_standalone(path.to_string_lossy().into_owned(), &content);
    print!("{}", parse::highlight::highlight_text(&ast, &lexed));
    for error in &ast.errors {
        parse::print_error(&ast, error);
    }
    if ast.errors.is_empty() { ExitCode::SUCCESS } else { ExitCode::FAILURE }
}

fn usage() -> String {
    let mut targets = String::new();
    for target in Target::ALL {
        if !targets.is_empty() {
            targets.push('|');
        }
        targets.push_str(target.to_str());
    }
    format!(
        "k1 {version}

Usage: k1 <command> [path] [options] [-- program args | test filters]

  path can be a standalone .k1 file, called a single-file module, or a directory that contains a build.k1 file

Commands:
  check, c    Typecheck
  build, b    Build the executable or library native object
  run, r      Build and run; pass program arguments after --
  test, t     Run the tests, at compile-time then via native executable;
              filters by name after --
  server      Browse the program's namespaces and code size in a browser
  setup       Run the given module's setup program
  clean       Delete the given module's .k1-out
  parse       Print one file's tokens as `<start> <len> <class>` lines for highlighting

Compile options, for check build run test server setup:
  --target <{targets}>
                       Linking a posix target other than this host's needs CC set
                       to a C compiler for that target
  --debug              Set k1/debug; build, run and test also emit full debug info
  -D <[module.]name[=expr]>  Set a module param, overrides 'configure' params;
                             if module is excluded, primary module is meant
                             if expr is excluded, 'true' is passed
  --no-cache           Skip the disk cache
  --dump-trace         Write the compile trace as folded stacks
  --chatty             Print timing summaries
  --no-optimize-ir     Skip k1's own IR optimizations

Program options, for check build run test server:
  --dump-module        Write the full typed program's data structures as text
  --dump-ir            Write the IR codegen consumes
  --dump-idents        Write the identifier pool with stats
  --profile            pprof flamegraph (profile feature builds)

Build options, for build run test:
  --optimize
  --sanitize           Link AddressSanitizer and UndefinedBehaviorSanitizer
  --filc               Compile and link through Fil-C (intel64-linux, needs K1_FILC)
  --emit-llvm          Write <out>/<program>.ll

Test options:
  --skip-static        Skip running the tests in the VM
  --skip-runtime       Skip the test executable: check plus the VM run
  --show-output        Print what passing tests printed, too

Setup options:
  --force              Rerun even if fresh

  -h, --help
  -V, --version
",
        version = env!("CARGO_PKG_VERSION"),
    )
}

enum Cli {
    Compile(CompileRequest, Vec<String>),
    Parse(PathBuf),
    Clean(PathBuf),
}

fn parse_cli() -> Result<Cli, lexopt::Error> {
    use lexopt::prelude::*;
    let mut parser = lexopt::Parser::from_env();
    let name = match parser.next()? {
        Some(Value(name)) => name.string()?,
        Some(Short('h') | Long("help")) => {
            print!("{}", usage());
            std::process::exit(0);
        }
        Some(Short('V') | Long("version")) => {
            println!("k1 {}", env!("CARGO_PKG_VERSION"));
            std::process::exit(0);
        }
        _ => return Err("the command comes first: k1 <command> [path] [options]".into()),
    };
    let unexpected =
        |arg: lexopt::Arg| -> lexopt::Error { format!("{name}: {}", arg.unexpected()).into() };
    if name == "parse" || name == "clean" {
        let path = match parser.next()? {
            Some(Value(path)) => Some(PathBuf::from(path)),
            Some(arg) => return Err(unexpected(arg)),
            None => None,
        };
        if let Some(arg) = parser.next()? {
            return Err(unexpected(arg));
        }
        return match (name.as_str(), path) {
            ("parse", None) => Err("parse needs a .k1 file".into()),
            ("parse", Some(path)) => Ok(Cli::Parse(path)),
            (_, path) => Ok(Cli::Clean(path.unwrap_or_else(|| PathBuf::from(".")))),
        };
    }
    let mut command = match name.as_str() {
        "check" | "c" => Command::Check,
        "build" | "b" => Command::Build,
        "run" | "r" => Command::Run,
        "test" | "t" => Command::Test,
        "server" => Command::Server,
        "setup" => Command::Setup { force: false },
        _ => return Err(format!("unknown command {name}").into()),
    };
    let codegens = command.codegens();
    let setup = matches!(command, Command::Setup { .. });
    let mut path = None;
    let mut trailing = Vec::new();
    let mut target = HOST_TARGET;
    let mut params = Vec::new();
    let mut tools = ToolFlags::default();
    let (mut optimize, mut debug, mut sanitize, mut filc) = (false, false, false, false);
    let (mut skip_static, mut skip_runtime, mut show_output) = (false, false, false);
    loop {
        if let Some(mut raw) = parser.try_raw_args()
            && raw.peek().is_some_and(|arg| arg == "--")
        {
            raw.next();
            for arg in raw {
                trailing.push(arg.into_string().map_err(|_| "argument is not UTF-8")?);
            }
            break;
        }
        let Some(arg) = parser.next()? else { break };
        match arg {
            Long("target") => {
                let target_name = parser.value()?.string()?;
                let Some(parsed) = Target::parse(&target_name) else {
                    return Err(format!("unknown target {target_name}").into());
                };
                target = parsed;
            }
            Long("debug") => debug = true,
            Short('D') => params.push(parser.value()?.string()?),
            Long("no-cache") => tools.cache = false,
            Long("dump-trace") => tools.dump_trace = true,
            Long("chatty") => tools.chatty = true,
            Long("no-optimize-ir") => tools.optimize_ir = false,
            Long("dump-module") if !setup => tools.dump_module = true,
            Long("dump-ir") if !setup => tools.dump_ir = true,
            Long("dump-idents") if !setup => tools.dump_idents = true,
            Long("profile") if !setup => tools.profile = true,
            Long("optimize") if codegens => optimize = true,
            Long("sanitize") if codegens => sanitize = true,
            Long("filc") if codegens => filc = true,
            Long("emit-llvm") if codegens => tools.emit_llvm = true,
            Long("skip-static") if command.is_test() => skip_static = true,
            Long("skip-runtime") if command.is_test() => skip_runtime = true,
            Long("show-output") if command.is_test() => show_output = true,
            Long("force") if setup => command = Command::Setup { force: true },
            Short('h') | Long("help") => {
                print!("{}", usage());
                std::process::exit(0);
            }
            Value(value) if path.is_none() => path = Some(PathBuf::from(value)),
            Value(value) => trailing.push(value.string()?),
            arg => return Err(unexpected(arg)),
        }
    }
    let build_options = optimize || sanitize || filc || tools.emit_llvm;
    let (command, static_tests, filter, program_args) = match (command, skip_static, skip_runtime) {
        (Command::Test, true, true) => {
            return Err("--skip-static and --skip-runtime together skip every test".into());
        }
        (Command::Test, false, true) if build_options => {
            return Err("--skip-runtime builds nothing, so it takes no build options".into());
        }
        (Command::Test, false, false) => (Command::Test, true, trailing, Vec::new()),
        (Command::Test, false, true) => (Command::Check, true, trailing, Vec::new()),
        (Command::Test, true, false) => (Command::Test, false, trailing, Vec::new()),
        (Command::Run, ..) => (Command::Run, false, Vec::new(), trailing),
        _ if !trailing.is_empty() => {
            return Err(format!("{name}: unexpected argument {:?}", trailing[0]).into());
        }
        (command, ..) => (command, false, Vec::new(), Vec::new()),
    };
    let path = path.unwrap_or_else(|| PathBuf::from("."));
    let mut request = CompileRequest::new(path, command);
    request.tests.static_tests = static_tests;
    request.tests.show_output = show_output;
    request.tests.filter = filter;
    let build = &mut request.build.default;
    build.target = target;
    build.optimize = optimize;
    build.debug = debug;
    build.sanitize = sanitize;
    build.filc = filc;
    request.build.params = params;
    request.tools = tools;
    Ok(Cli::Compile(request, program_args))
}

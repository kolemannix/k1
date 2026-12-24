use std::fs;
use std::fs::File;
use std::io::{IsTerminal, Read};
use std::os::unix::prelude::{AsRawFd, ExitStatusExt};
use std::path::Path;
use std::sync::Arc;

use crate::kmem::{List, MStr, Mem};
use crate::lex::Span;
use crate::parse::{IdentPool, Interner, StringId, write_source_location};
use crate::plan::{BuildPlan, LibKind, PlannedLib};
use crate::typer::{
    HostProgram, K1Message, K1Result, MemTmp, MessageLevel, NamespaceId, TmpList, TypedProgram,
};
use crate::{SV8, ir, kbail, kpath, typer};
use anyhow::{Result, bail};
use inkwell::context::Context;
use log::{error, info};

use crate::codegen_llvm::{
    self, Cg, CgError, CgKind, CodegenRoots, Pipeline, UnitOutput, UnitTiming,
};
use crate::typer::trace::{FrameId, TraceKind};

use std::path::PathBuf;

pub const MAC_SDK_VERSION: &str = "15.0.0";
pub const MAC_SDK_SYSROOT: &str = "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk";

/// Who provides `ns platform`: a posix flavor, WASI, or `bare` -- the consumer
/// of the emitted object provides the k1_platform_* symbols
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Platform {
    PosixLinux,
    PosixMacos,
    Wasi,
    Bare,
}

impl Platform {
    pub fn dylib_ext(&self) -> &'static str {
        match self {
            Platform::PosixLinux => "so",
            Platform::PosixMacos => "dylib",
            Platform::Wasi | Platform::Bare => unreachable!("no dylibs on wasi or bare"),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Arch {
    Intel,
    Arm,
    Wasm,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
/// A target is an (arch, platform) pair; I just do a simple exhaustive enum of
/// the pairs that are real rather than a 'target triple' type of struct where
/// very few values of that type are actually valid. Bare targets emit objects
/// only: k1 never links them, and their ELF/wasm object format follows the arch
pub enum Target {
    Intel64Linux,
    Arm64Linux,
    Arm64Macos,
    Wasm64Wasi,
    Intel64Bare,
    Arm64Bare,
    Wasm64Bare,
}

impl Target {
    pub const ALL: [Target; 7] = [
        Target::Intel64Linux,
        Target::Arm64Linux,
        Target::Arm64Macos,
        Target::Wasm64Wasi,
        Target::Intel64Bare,
        Target::Arm64Bare,
        Target::Wasm64Bare,
    ];

    pub fn parse(name: &str) -> Option<Target> {
        Target::ALL.into_iter().find(|t| t.to_str() == name)
    }

    pub fn platform(&self) -> Platform {
        match self {
            Target::Intel64Linux | Target::Arm64Linux => Platform::PosixLinux,
            Target::Arm64Macos => Platform::PosixMacos,
            Target::Wasm64Wasi => Platform::Wasi,
            Target::Intel64Bare | Target::Arm64Bare | Target::Wasm64Bare => Platform::Bare,
        }
    }
    pub fn to_str(&self) -> &'static str {
        match self {
            Target::Intel64Linux => "intel64-linux",
            Target::Arm64Linux => "arm64-linux",
            Target::Arm64Macos => "arm64-macos",
            Target::Wasm64Wasi => "wasm64-wasi",
            Target::Intel64Bare => "intel64-bare",
            Target::Arm64Bare => "arm64-bare",
            Target::Wasm64Bare => "wasm64-bare",
        }
    }
    pub fn arch(&self) -> Arch {
        match self {
            Target::Intel64Linux | Target::Intel64Bare => Arch::Intel,
            Target::Arm64Linux | Target::Arm64Macos | Target::Arm64Bare => Arch::Arm,
            Target::Wasm64Wasi | Target::Wasm64Bare => Arch::Wasm,
        }
    }
}

pub const HOST_TARGET: Target = if cfg!(all(target_arch = "aarch64", target_os = "macos")) {
    Target::Arm64Macos
} else if cfg!(all(target_arch = "x86_64", target_os = "linux")) {
    Target::Intel64Linux
} else if cfg!(all(target_arch = "aarch64", target_os = "linux")) {
    Target::Arm64Linux
} else {
    panic!("k1 runs on arm64-macos, intel64-linux and arm64-linux")
};

#[derive(Debug, Clone, Copy)]
pub struct BuildConfig {
    pub target: Target,
    pub cpu: StringId,
    pub features: StringId,
    pub optimize: bool,
    pub debug: bool,
    pub no_std: bool,
    pub sanitize: bool,
    pub filc: bool,
}

impl BuildConfig {
    pub fn new(target: Target, strings: &mut Interner) -> BuildConfig {
        let empty = strings.intern("");
        BuildConfig {
            target,
            cpu: empty,
            features: empty,
            optimize: false,
            debug: false,
            no_std: false,
            sanitize: false,
            filc: false,
        }
    }

    pub fn resolve(self, strings: &mut Interner) -> Result<BuildConfig, &'static str> {
        let target = self.target;
        if self.filc && target != Target::Intel64Linux {
            return Err("filc requires target intel64-linux; Fil-C only supports Linux/x86_64");
        }
        if self.filc && self.sanitize {
            return Err("filc and sanitize are mutually exclusive");
        }
        let native = target == HOST_TARGET;
        let (baseline_cpu, baseline_features) = if native {
            ("native", "")
        } else {
            match target.arch() {
                Arch::Intel => ("x86-64-v2", ""),
                Arch::Arm => ("generic", "+neon"),
                Arch::Wasm => (
                    "generic",
                    "+simd128,+bulk-memory,+sign-ext,+mutable-globals,+nontrapping-fptoint",
                ),
            }
        };
        let cpu = match strings.get(self.cpu) {
            "" => baseline_cpu,
            "native" if !native => return Err("cpu \"native\" requires the host target"),
            cpu => cpu,
        };
        let features = match (strings.get(self.cpu), strings.get(self.features)) {
            ("", "") => baseline_features,
            (_, features) => features,
        };
        Ok(BuildConfig { cpu: strings.intern(cpu), features: strings.intern(features), ..self })
    }

    pub fn simd_bytes(&self, strings: &Interner) -> u32 {
        let mut simd_bytes = 16;
        for feature in strings.get(self.features).split(',') {
            let width = match feature {
                "+avx512f" => 64,
                "+avx2" => 32,
                _ => 16,
            };
            simd_bytes = simd_bytes.max(width);
        }
        #[cfg(target_arch = "x86_64")]
        if strings.get(self.cpu) == "native" {
            if std::arch::is_x86_feature_detected!("avx512f") {
                simd_bytes = 64;
            } else if std::arch::is_x86_feature_detected!("avx2") {
                simd_bytes = 32;
            }
        }
        simd_bytes
    }

    pub fn vector_abi_bytes(&self, strings: &Interner) -> u32 {
        if self.target.arch() != Arch::Intel {
            return 16;
        }
        let mut vector_abi_bytes = 16;
        for feature in strings.get(self.features).split(',') {
            let width = if feature.starts_with("+avx512") {
                64
            } else if feature.starts_with("+avx") {
                32
            } else {
                16
            };
            vector_abi_bytes = vector_abi_bytes.max(width);
        }
        #[cfg(target_arch = "x86_64")]
        if strings.get(self.cpu) == "native" {
            if std::arch::is_x86_feature_detected!("avx512f") {
                vector_abi_bytes = 64;
            } else if std::arch::is_x86_feature_detected!("avx") {
                vector_abi_bytes = 32;
            }
        }
        vector_abi_bytes
    }

    pub fn add_to_hash(
        &self,
        strings: &Interner,
        hash: crate::snap::InputsHash,
    ) -> crate::snap::InputsHash {
        let BuildConfig { target, cpu, features, optimize, debug, no_std, sanitize, filc } = *self;
        hash.add(&[
            target.to_str().as_bytes(),
            strings.get(cpu).as_bytes(),
            strings.get(features).as_bytes(),
            &self.simd_bytes(strings).to_le_bytes(),
            &[optimize, debug, no_std, sanitize, filc].map(|b| b as u8),
        ])
    }
}

pub struct BuildRequest {
    pub default: BuildConfig,
    pub command: Command,
    pub params: Vec<String>,
    pub editor: bool,
}

impl BuildRequest {
    pub fn hash(
        &self,
        strings: &Interner,
        idents: &IdentPool,
        config: &CompilerConfig,
    ) -> crate::snap::InputsHash {
        let mut hash = self.default.add_to_hash(
            strings,
            crate::snap::InputsHash::ZERO.add(&[
                b"build-request",
                idents.get_string(config.src_path).as_bytes(),
                idents.get_string(config.k1_home).as_bytes(),
                self.command.request_name().as_bytes(),
                HOST_TARGET.to_str().as_bytes(),
                &[self.editor as u8],
            ]),
        );
        for param in &self.params {
            hash = hash.add(&[param.as_bytes()]);
        }
        hash
    }
}

pub const OUT_DIR_NAME: &str = ".k1-out";

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Command {
    Check,
    Build,
    Run,
    Test,
    Server,
    Setup { force: bool },
}

impl Command {
    pub fn is_test(&self) -> bool {
        matches!(self, Command::Test)
    }

    pub fn codegens(&self) -> bool {
        matches!(self, Command::Build | Command::Run | Command::Test)
    }

    pub fn request_name(&self) -> &'static str {
        match self {
            Command::Check | Command::Setup { .. } => "check",
            Command::Build => "build",
            Command::Run => "run",
            Command::Test => "test",
            Command::Server => "server",
        }
    }

    pub fn inputs_hash_byte(&self) -> u8 {
        match self {
            Command::Check => 0,
            Command::Build => 1,
            Command::Run => 2,
            Command::Test => 3,
            Command::Server => 4,
            Command::Setup { force: false } => 5,
            Command::Setup { force: true } => 6,
        }
    }
}

#[derive(Debug, Clone, Copy)]
pub struct ToolFlags {
    pub emit_llvm: bool,
    pub dump_module: bool,
    pub dump_ir: bool,
    pub dump_idents: bool,
    pub dump_trace: bool,
    pub profile: bool,
    pub chatty: bool,
    pub optimize_ir: bool,
    pub cache: bool,
}

impl Default for ToolFlags {
    fn default() -> ToolFlags {
        ToolFlags {
            emit_llvm: false,
            dump_module: false,
            dump_ir: false,
            dump_idents: false,
            dump_trace: false,
            profile: false,
            chatty: false,
            optimize_ir: true,
            cache: true,
        }
    }
}

impl ToolFlags {
    pub fn record_trace(&self) -> bool {
        self.chatty || self.dump_trace
    }
}

pub struct CompileRequest {
    pub path: PathBuf,
    pub strings: Interner,
    pub build: BuildRequest,
    pub tools: ToolFlags,
    pub k1_home: Option<String>,
    pub lsp: LspCompileOptions,
    pub tests: TestRequest,
}

#[derive(Debug, Clone, Default)]
pub struct TestRequest {
    pub static_tests: bool,
    pub filter: Vec<String>,
    pub show_output: bool,
}

impl CompileRequest {
    pub fn new(path: PathBuf, command: Command) -> CompileRequest {
        let mut strings = Interner::make_small();
        let default = BuildConfig::new(HOST_TARGET, &mut strings);
        CompileRequest {
            path,
            strings,
            build: BuildRequest { default, command, params: Vec::new(), editor: false },
            tools: ToolFlags::default(),
            k1_home: None,
            lsp: LspCompileOptions::default(),
            tests: TestRequest { static_tests: command.is_test(), ..TestRequest::default() },
        }
    }
}

/// All paths are canonical UTF-8 strings interned in the ident pool; see kpath
#[derive(Debug, Clone, Copy)]
pub struct CompilerConfig {
    pub src_path: StringId,
    pub home_dir: StringId,
    pub k1_home: StringId,
    pub command: Command,
    pub test: bool,
    pub out_dir: StringId,
    pub out_dir_generated: StringId,
    pub cache_dir: StringId,
    pub tools: ToolFlags,
}

impl CompilerConfig {
    pub fn reintern(self, from: &IdentPool, to: &IdentPool) -> CompilerConfig {
        let move_id = |id: StringId| to.intern(from.get_string(id));
        CompilerConfig {
            src_path: move_id(self.src_path),
            home_dir: move_id(self.home_dir),
            k1_home: move_id(self.k1_home),
            out_dir: move_id(self.out_dir),
            out_dir_generated: move_id(self.out_dir_generated),
            cache_dir: move_id(self.cache_dir),
            ..self
        }
    }
}

pub type SourceOverlay = fxhash::FxHashMap<String, String>;

#[derive(Debug, Clone, Default)]
pub struct LspCompileOptions {
    /// canonicalized path -> content to compile instead of the file on disk
    pub source_overlay: Arc<SourceOverlay>,
    /// Arms completion-marker recording and parse-error tolerance; see
    /// TypedProgram::completion
    pub completion: bool,
    pub progress_sink: Option<crate::typer::trace::LiveProgressSink>,
    pub host_mode: HostProgramMode,
    pub previous_inputs_hashes: Option<Vec<crate::snap::InputsHash>>,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum HostProgramMode {
    #[default]
    Discard,
    Keep {
        inputs_hash: Option<crate::snap::InputsHash>,
    },
}

/// Type size assertion. The first argument is a type and the second argument is its expected size.
/// Cool trick from rustc.
#[macro_export]
macro_rules! static_assert_size {
    ($ty:ty, $size:expr) => {
        const _: [(); $size] = [(); ::std::mem::size_of::<$ty>()];
    };
}

#[macro_export]
macro_rules! static_assert_niched {
    ($ty:ty) => {
        static_assert_size!(Option<$ty>, ::std::mem::size_of::<$ty>());
    };
}

pub enum CompileProgramError {
    Build(String),
    TyperFailure(Box<TypedProgram>),
}

struct CwdGuard {
    prev: PathBuf,
}

impl CwdGuard {
    fn enter(dir: &str) -> CwdGuard {
        let prev = std::env::current_dir().unwrap();
        std::env::set_current_dir(Path::new(dir))
            .unwrap_or_else(|e| panic!("Failed to set cwd to {dir}: {e}"));
        CwdGuard { prev }
    }
}

impl Drop for CwdGuard {
    fn drop(&mut self) {
        let _ = std::env::set_current_dir(&self.prev);
    }
}

fn resolve_src_path<Tag>(
    scratch: &mut Mem<Tag>,
    path: &Path,
    overlay: &SourceOverlay,
) -> std::result::Result<(String, Option<String>), String> {
    let requested = kpath::canonicalize_owned(path).map_err(|e| e.to_string())?;
    if !Path::new(&requested).exists() && !overlay.contains_key(&requested) {
        return Err(format!("No such file or directory: {requested}"));
    }
    if !Path::new(&requested).is_dir() || has_build_file(scratch, &requested, overlay) {
        return Ok((requested, None));
    }
    match find_build_dir(scratch, &requested, None, overlay) {
        Some(submodule_owner) => Ok((submodule_owner.to_string(), Some(requested))),
        None => Err(format!("{requested} has no {}", crate::plan::BUILD_FILE_NAME)),
    }
}

/// Requires a canonicalized src_path
fn module_home_from_src_path(src_path: &str) -> (bool, &str, &str) {
    if Path::new(src_path).is_dir() {
        (true, src_path, kpath::file_name(src_path))
    } else {
        (false, kpath::parent(src_path), kpath::file_stem(src_path))
    }
}

pub fn clean_module(path: &Path) -> std::result::Result<(), String> {
    let (src_path, _) = resolve_src_path(&mut Mem::<()>::make(), path, &SourceOverlay::default())?;
    let (_, home_dir, _) = module_home_from_src_path(&src_path);
    let out_dir = Path::new(home_dir).join(OUT_DIR_NAME);
    match fs::remove_dir_all(&out_dir) {
        Err(e) if e.kind() != std::io::ErrorKind::NotFound => {
            Err(format!("cannot delete {}: {e}", out_dir.display()))
        }
        _ => Ok(()),
    }
}

pub fn source_exists(path: &str, overlay: &SourceOverlay) -> bool {
    overlay.contains_key(path) || Path::new(path).is_file()
}

pub(crate) fn has_build_file<Tag>(
    scratch: &mut Mem<Tag>,
    dir: &str,
    overlay: &SourceOverlay,
) -> bool {
    let mark = scratch.mark();
    let build_file = kpath::join_str_tmp(scratch, dir, crate::plan::BUILD_FILE_NAME);
    let exists = source_exists(build_file.as_str(), overlay);
    scratch.reset_to(mark);
    exists
}

fn find_build_dir<'a, Tag>(
    scratch: &mut Mem<Tag>,
    dir: &'a str,
    root: Option<&str>,
    overlay: &SourceOverlay,
) -> Option<&'a str> {
    let mut dir = dir;
    loop {
        if has_build_file(scratch, dir, overlay) {
            return Some(dir);
        }
        let parent = kpath::parent(dir);
        if root == Some(dir) || parent == dir || parent.is_empty() {
            return None;
        }
        dir = parent;
    }
}

pub fn find_check_target_for_file(
    file: &str,
    root: Option<&str>,
    overlay: &SourceOverlay,
) -> PathBuf {
    let mut scratch: Mem = Mem::make();
    let dir = find_build_dir(&mut scratch, kpath::parent(file), root, overlay);
    PathBuf::from(dir.unwrap_or(file))
}

pub struct SourceFile {
    /// canonical absolute
    pub path: &'static str,
    pub content: &'static str,
    pub content_hash: u64,
    pub newline_positions: &'static [u32],
    pub lexed: crate::lex::Lexed,
}

/// One module's sources, with the arena of each thread that read and lexed them
pub struct ModuleFiles {
    pub mems: Vec<Mem<ModuleFiles>>,
    pub files: Vec<SourceFile>,
}

fn read_file<Tag>(mem: &mut Mem<Tag>, path: &str) -> std::io::Result<&'static str> {
    let mut file = File::open(Path::new(path))?;
    let mut buf = mem.push_slice_uninit::<u8>(file.metadata()?.len() as usize + 1);
    let mut len = 0;
    loop {
        if len == buf.len() {
            let grown = mem.push_slice_uninit::<u8>(2 * len);
            grown[..len].copy_from_slice(buf);
            buf = grown;
        }
        let n = file.read(&mut buf[len..])?;
        if n == 0 {
            break;
        }
        len += n;
    }
    match std::str::from_utf8(&buf[..len]) {
        Ok(content) => Ok(content),
        Err(e) => Err(std::io::Error::new(std::io::ErrorKind::InvalidData, e)),
    }
}

pub fn read_source<Tag>(
    mem: &mut Mem<Tag>,
    path: &str,
    overlay: &SourceOverlay,
) -> Result<&'static str, String> {
    match overlay.get(path) {
        Some(content) => Ok(mem.push_str(content).as_str()),
        None => read_file(mem, path).map_err(|e| format!("Failed to read source file {path}: {e}")),
    }
}

#[derive(Clone, Copy)]
struct DirEntry {
    /// lossy unless `is_utf8`
    name: &'static str,
    is_utf8: bool,
    is_file: bool,
    is_dir: bool,
}

fn list_dir<Tag>(mem: &mut Mem<Tag>, dir: &str) -> std::io::Result<List<DirEntry, Tag>> {
    #[cfg(target_os = "linux")]
    use libc::__errno_location as errno_location;
    #[cfg(target_os = "macos")]
    use libc::__error as errno_location;

    let c_path = mem.format_str(format_args!("{dir}\0"));
    let stream = unsafe { libc::opendir(c_path.as_str().as_ptr().cast()) };
    if stream.is_null() {
        return Err(std::io::Error::last_os_error());
    }
    let mut entries = mem.new_list(0);
    let result = loop {
        unsafe { *errno_location() = 0 };
        let entry = unsafe { libc::readdir(stream) };
        if entry.is_null() {
            let e = std::io::Error::last_os_error();
            break if e.raw_os_error() == Some(0) { Ok(entries) } else { Err(e) };
        }
        let name = unsafe { std::ffi::CStr::from_ptr((&raw const (*entry).d_name).cast()) };
        let is_utf8 = name.to_str().is_ok();
        let name = name.to_string_lossy();
        if name == "." || name == ".." {
            continue;
        }
        let name = mem.push_str(name).as_str();
        let (is_file, is_dir) = match unsafe { (*entry).d_type } {
            libc::DT_UNKNOWN => {
                let path = kpath::join_str_tmp(mem, dir, name);
                match fs::symlink_metadata(Path::new(path.as_str())) {
                    Ok(meta) => (meta.is_file(), meta.is_dir()),
                    Err(_) => (false, false),
                }
            }
            kind => (kind == libc::DT_REG, kind == libc::DT_DIR),
        };
        entries.push_grow(mem, DirEntry { name, is_utf8, is_file, is_dir });
    };
    unsafe { libc::closedir(stream) };
    result
}

const SOURCE_BYTES_PER_WORKER: usize = crate::MEGABYTE;

enum SourceWork {
    Lexed { file: usize, lexed: crate::lex::Lexed },
    Scanned { file: usize, content_hash: u64, newline_positions: &'static [u32] },
}

fn read_and_lex_source_files(
    mut mem: Mem<ModuleFiles>,
    paths: &[&'static str],
    overlay: &SourceOverlay,
    source_bytes: std::sync::mpsc::Sender<usize>,
) -> Result<ModuleFiles, String> {
    let file_count = paths.len();
    let mut contents: List<&str, ModuleFiles> = mem.new_list(file_count as u32);
    for path in paths {
        let content = read_source(&mut mem, path, overlay)?;
        contents.push(content);
    }
    let contents = contents.as_slice();
    let mut largest_first: List<usize, ModuleFiles> = mem.new_list(file_count as u32);
    for index in 0..file_count {
        largest_first.push(index);
    }
    largest_first.sort_unstable_by_key(|&index| (std::cmp::Reverse(contents[index].len()), index));
    let largest_first = largest_first.as_slice();
    let mut total_bytes = 0;
    for content in contents {
        total_bytes += content.len();
    }
    let _ = source_bytes.send(total_bytes);
    let task_count = 2 * file_count;
    let worker_count =
        crate::get_thread_limit().min(task_count).min(1 + total_bytes / SOURCE_BYTES_PER_WORKER);
    let next_task = std::sync::atomic::AtomicUsize::new(0);
    let work = |mut mem: Mem<ModuleFiles>| {
        let mut done = Vec::new();
        loop {
            let task = next_task.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            if task >= task_count {
                return (mem, done);
            }
            let file = largest_first[task % file_count];
            let content = contents[file];
            if task < file_count {
                done.push(SourceWork::Lexed { file, lexed: crate::lex::lex(&mut mem, content) });
            } else {
                done.push(SourceWork::Scanned {
                    file,
                    content_hash: content_hash64(content.as_bytes()),
                    newline_positions: crate::parse::newline_positions(&mut mem, content)
                        .as_slice(),
                });
            }
        }
    };
    let finished = std::thread::scope(|s| {
        let mut workers = Vec::with_capacity(worker_count);
        for _ in 1..worker_count {
            workers.push(s.spawn(|| work(Mem::make())));
        }
        let mut finished = vec![work(mem)];
        for worker in workers {
            finished.push(worker.join().expect("source worker thread panicked"));
        }
        finished
    });
    let mut lexeds = Vec::with_capacity(file_count);
    let mut scans = Vec::with_capacity(file_count);
    for _ in 0..file_count {
        lexeds.push(None);
        scans.push(None);
    }
    let mut mems = Vec::with_capacity(worker_count);
    for (mem, done) in finished {
        mems.push(mem);
        for item in done {
            match item {
                SourceWork::Lexed { file, lexed } => lexeds[file] = Some(lexed),
                SourceWork::Scanned { file, content_hash, newline_positions } => {
                    scans[file] = Some((content_hash, newline_positions))
                }
            }
        }
    }
    let mut files = Vec::with_capacity(file_count);
    for (index, (scan, lexed)) in scans.into_iter().zip(lexeds).enumerate() {
        let (content_hash, newline_positions) = scan.unwrap();
        files.push(SourceFile {
            path: paths[index],
            content: contents[index],
            content_hash,
            newline_positions,
            lexed: lexed.unwrap(),
        });
    }
    Ok(ModuleFiles { mems, files })
}

pub(crate) fn is_skipped_module_dir<Tag>(
    scratch: &mut Mem<Tag>,
    dir: &str,
    excludes: &[impl AsRef<str>],
    overlay: &SourceOverlay,
) -> bool {
    kpath::file_name(dir).starts_with('.')
        || excludes.iter().any(|e| e.as_ref() == dir)
        || has_build_file(scratch, dir, overlay)
}

fn collect_module_source_paths(
    mem: &mut Mem<ModuleFiles>,
    module_dir: &str,
    is_core: bool,
    excludes: &[String],
    overlay: &SourceOverlay,
) -> Result<List<&'static str, ModuleFiles>, String> {
    let is_k1 = |path: &str| Path::new(path).extension().is_some_and(|ext| ext == "k1");
    let mut files: List<&'static str, ModuleFiles> = mem.new_list(0);
    let mut dirs: List<&'static str, ModuleFiles> = mem.new_list(0);
    let root = mem.push_str(module_dir).as_str();
    dirs.push_grow(mem, root);
    while let Some(dir) = dirs.pop() {
        let entries =
            list_dir(mem, dir).map_err(|e| format!("Failed to list module dir {dir}: {e}"))?;
        for entry in entries.iter() {
            if !entry.is_dir && !is_k1(entry.name) {
                continue;
            }
            if !entry.is_utf8 {
                return Err(format!("file name is not valid UTF-8: {dir}/{}", entry.name));
            }
            let path = kpath::join_str_tmp(mem, dir, entry.name).as_str();
            if entry.is_dir {
                if !is_skipped_module_dir(mem, path, excludes, overlay) {
                    dirs.push_grow(mem, path);
                }
            } else if dir != module_dir || entry.name != crate::plan::BUILD_FILE_NAME {
                files.push_grow(mem, path);
            }
        }
    }
    for path in overlay.keys() {
        if !is_k1(path) || files.iter().any(|file| *file == path) {
            continue;
        }
        let Some(rest) = path.strip_prefix(module_dir).and_then(|r| r.strip_prefix('/')) else {
            continue;
        };
        if rest == crate::plan::BUILD_FILE_NAME {
            continue;
        }
        let mut dir = kpath::parent(path);
        while dir.len() > module_dir.len() && !is_skipped_module_dir(mem, dir, excludes, overlay) {
            dir = kpath::parent(dir);
        }
        if dir.len() == module_dir.len() {
            let path = mem.push_str(path).as_str();
            files.push_grow(mem, path);
        }
    }
    files.sort_unstable();
    if is_core
        && let Some(builtin) =
            files.as_slice().iter().position(|f| kpath::file_name(f) == "builtin.k1")
    {
        files[0..builtin + 1].rotate_right(1);
    }
    Ok(files)
}

pub fn spawn_module_sources_read(
    path: &str,
    is_dir: bool,
    is_core: bool,
    excludes: &Arc<[String]>,
    source_overlay: &Arc<SourceOverlay>,
) -> ModuleSources {
    let excludes = excludes.clone();
    let overlay = source_overlay.clone();
    let path = path.to_string();
    let (source_bytes_tx, source_bytes) = std::sync::mpsc::channel();
    let read = move || {
        let mut mem = Mem::make();
        let paths = if is_dir {
            collect_module_source_paths(&mut mem, &path, is_core, &excludes, &overlay)?
        } else {
            let mut paths = mem.new_list(1);
            paths.push(mem.push_str(&path).as_str());
            paths
        };
        read_and_lex_source_files(mem, paths.as_slice(), &overlay, source_bytes_tx)
    };
    if crate::get_thread_limit() == 1 {
        return ModuleSources::Read(read());
    }
    ModuleSources::Reading(std::thread::spawn(read), source_bytes)
}

pub enum ModuleSources {
    Reading(std::thread::JoinHandle<Result<ModuleFiles, String>>, std::sync::mpsc::Receiver<usize>),
    Read(Result<ModuleFiles, String>),
}

impl ModuleSources {
    pub fn wait_source_bytes(&self) -> Option<usize> {
        match self {
            ModuleSources::Reading(_, source_bytes) => source_bytes.recv().ok(),
            ModuleSources::Read(_) => None,
        }
    }

    pub fn wait(&mut self) -> &Result<ModuleFiles, String> {
        if let ModuleSources::Reading(..) = self {
            let ModuleSources::Reading(reader, _) =
                std::mem::replace(self, ModuleSources::Read(Err(String::new())))
            else {
                unreachable!()
            };
            *self =
                ModuleSources::Read(reader.join().expect("module sources reader thread panicked"));
        }
        match self {
            ModuleSources::Read(result) => result,
            ModuleSources::Reading(..) => unreachable!(),
        }
    }

    pub fn join(self) -> Result<ModuleFiles, String> {
        match self {
            ModuleSources::Reading(reader, _) => {
                reader.join().expect("module sources reader thread panicked")
            }
            ModuleSources::Read(result) => result,
        }
    }
}

pub fn content_hash64(bytes: &[u8]) -> u64 {
    xxhash_rust::xxh3::xxh3_64(bytes)
}

fn hash_file_content64<Tag>(scratch: &mut Mem<Tag>, path: &str) -> std::io::Result<u64> {
    let mut file = File::open(Path::new(path))?;
    let mut h = xxhash_rust::xxh3::Xxh3::new();
    let mark = scratch.mark();
    let buf = scratch.push_slice_uninit::<u8>(64 * crate::KILOBYTE);
    loop {
        let n = file.read(buf)?;
        if n == 0 {
            break;
        }
        h.update(&buf[..n]);
    }
    scratch.reset_to(mark);
    Ok(h.digest())
}

pub struct SetupRequest {
    pub module_dir: StringId,
    pub module_name: StringId,
    pub build_hash: u64,
    pub params_hash: u64,
    pub outputs: SV8<StringId>,
    pub target: Target,
    pub force: bool,
}

/// Live for the duration of one setup run: holds the cross-process lock and the
/// module dir as cwd, which `fn setup` runs in
pub struct StartedSetup {
    _lock: SetupLock,
    _cwd: CwdGuard,
}

/// `None` when the declared outputs are already fresh. Otherwise the stamp is
/// cleared and the declared outputs removed, so a failed run reads as stale
pub fn start_setup<Tag>(
    idents: &IdentPool,
    req: &SetupRequest,
    scratch: &mut Mem<Tag>,
) -> anyhow::Result<Option<StartedSetup>> {
    let module_dir = idents.get_string(req.module_dir);
    if !req.force && check_setup(idents, req, scratch) {
        return Ok(None);
    }
    let setup_out_dir = kpath::join_tmp(scratch, idents, req.module_dir, (OUT_DIR_NAME, "setup"));
    fs::create_dir_all(Path::new(setup_out_dir.as_str()))?;
    let lock_path = kpath::join_tmp(scratch, idents, setup_out_dir.as_str(), "lock");
    let lock = SetupLock::acquire(lock_path.as_str())?;
    if !req.force && check_setup(idents, req, scratch) {
        return Ok(None);
    }

    let stamp_path = kpath::join_tmp(scratch, idents, setup_out_dir.as_str(), "stamp");
    let _ = fs::remove_file(Path::new(stamp_path.as_str()));
    for output in &req.outputs {
        let output_path = kpath::join_tmp(scratch, idents, req.module_dir, *output);
        let p = Path::new(output_path.as_str());
        if p.is_dir() {
            fs::remove_dir_all(p)?;
        } else if p.exists() {
            fs::remove_file(p)?;
        }
    }
    Ok(Some(StartedSetup { _lock: lock, _cwd: CwdGuard::enter(module_dir) }))
}

pub fn finish_setup<Tag>(
    idents: &IdentPool,
    req: &SetupRequest,
    _started: StartedSetup,
    mut tracked: TrackedInputs,
    scratch: &mut Mem<Tag>,
) -> Result<()> {
    let outputs = collect_output_files_for_setup(scratch, idents, req, &[])?;
    if let Some(missing) = outputs.iter().find(|output| output.hash == 0) {
        bail!(
            "fn setup for module '{}' completed but did not produce declared output '{}'",
            idents.get_string(req.module_name),
            missing.path
        );
    }
    drop_declared_outputs(idents, req, &mut tracked.files);
    let stamp_path =
        kpath::join_tmp(scratch, idents, req.module_dir, (OUT_DIR_NAME, ("setup", "stamp")));
    let header = generate_stamp_header(scratch, idents, req);
    let stamp_content =
        generate_stamp_text(scratch, header, &tracked.paths, &tracked.files, &outputs);
    fs::write(Path::new(stamp_path.as_str()), stamp_content.as_str())?;
    Ok(())
}

#[derive(Clone, Copy)]
struct StampFile {
    path: &'static str,
    size: u64,
    mtime_ns: u64,
    hash: u64,
}

fn stamp_files_match(recorded: &[StampFile], current: &[StampFile]) -> bool {
    recorded.len() == current.len()
        && recorded.iter().zip(current).all(|(a, b)| a.hash == b.hash && a.path == b.path)
}

fn sort_stamp_files_by_path<Tag>(
    scratch: &mut Mem<Tag>,
    files: &[StampFile],
) -> List<StampFile, Tag> {
    let mut sorted = scratch.new_list(files.len() as u32);
    sorted.extend(files);
    sorted.sort_unstable_by_key(|f| f.path);
    sorted
}

fn restamp_files<Tag>(
    scratch: &mut Mem<Tag>,
    base_dir: &str,
    paths: &[&str],
    recorded: &[StampFile],
) -> Result<List<StampFile, Tag>> {
    let known = sort_stamp_files_by_path(scratch, recorded);
    let mut current = scratch.new_list(recorded.len() as u32);
    for path in paths {
        collect_and_stamp_files(scratch, base_dir, path, &known, &mut current)?;
    }
    Ok(current)
}

pub struct TrackedInputs {
    mem: Mem<TrackedInputs>,
    paths: List<&'static str, TrackedInputs>,
    files: List<StampFile, TrackedInputs>,
}

impl Default for TrackedInputs {
    fn default() -> TrackedInputs {
        TrackedInputs { mem: Mem::make(), paths: List::empty(), files: List::empty() }
    }
}

impl TrackedInputs {
    fn push_path(&mut self, path: &str) {
        let path = self.mem.push_str(path).as_str();
        self.paths.push_grow(&mut self.mem, path);
    }

    fn push_file(&mut self, path: &str, [size, mtime_ns, hash]: [u64; 3]) {
        let path = self.mem.push_str(path).as_str();
        self.files.push_grow(&mut self.mem, StampFile { path, size, mtime_ns, hash });
    }

    pub fn track<Tag>(&mut self, scratch: &mut Mem<Tag>, path: &str) -> Result<()> {
        if self.paths.contains(&path) {
            return Ok(());
        }
        let mark = scratch.mark();
        let mut files = scratch.new_list(0);
        collect_and_stamp_files(scratch, "", path, &[], &mut files)?;
        for f in files.iter() {
            self.push_file(f.path, [f.size, f.mtime_ns, f.hash]);
        }
        self.push_path(path);
        scratch.reset_to(mark);
        Ok(())
    }

    pub fn is_current<Tag>(&self, scratch: &mut Mem<Tag>) -> bool {
        let mark = scratch.mark();
        let is_current = match restamp_files(scratch, "", &self.paths, &self.files) {
            Ok(current) => stamp_files_match(&self.files, &current),
            Err(_) => false,
        };
        scratch.reset_to(mark);
        is_current
    }

    pub fn add_to_hash(&self, mut hash: crate::snap::InputsHash) -> crate::snap::InputsHash {
        for f in self.files.iter() {
            hash = hash.add(&[f.path.as_bytes(), &f.hash.to_le_bytes()]);
        }
        hash
    }

    pub fn snap(&self, w: &mut crate::snap::SnapWriter) {
        w.write_len(self.paths.len());
        for path in self.paths.iter() {
            w.write_str(path);
        }
        w.write_len(self.files.len());
        for f in self.files.iter() {
            w.write_str(f.path);
            w.write_t(&[f.size, f.mtime_ns, f.hash]);
        }
    }

    pub fn restore(r: &mut crate::snap::SnapReader) -> TrackedInputs {
        let mut tracked = TrackedInputs::default();
        for _ in 0..r.read_len() {
            tracked.push_path(r.str());
        }
        for _ in 0..r.read_len() {
            tracked.push_file(r.str(), r.read_t());
        }
        tracked
    }
}

fn collect_and_stamp_files<Tag>(
    mem: &mut Mem<Tag>,
    base_dir: &str,
    path: &str,
    known_by_path: &[StampFile],
    out: &mut List<StampFile, Tag>,
) -> Result<()> {
    let resolved = if base_dir.is_empty() || path.starts_with('/') {
        mem.push_str(path).as_str()
    } else {
        kpath::join_str_tmp(mem, base_dir, path).as_str()
    };
    let Ok(meta) = fs::metadata(Path::new(resolved)) else {
        let path = mem.push_str(path).as_str();
        out.push_grow(mem, StampFile { path, size: 0, mtime_ns: 0, hash: 0 });
        return Ok(());
    };
    let mut files = mem.new_list(0);
    if meta.is_file() {
        files.push_grow(mem, resolved);
    } else if meta.is_dir() {
        collect_files_within_dir(mem, resolved, &mut files)?;
    } else {
        bail!("'{resolved}' is neither a file nor a folder");
    }
    files.sort_unstable();
    // a file whose size and mtime match its known entry keeps that entry's hash
    for &file in files.iter() {
        let recorded_path =
            mem.format_str(format_args!("{path}{}", &file[resolved.len()..])).as_str();
        let meta = fs::metadata(Path::new(file))
            .map_err(|e| anyhow::anyhow!("failed to stat {file}: {e}"))?;
        let size = meta.len();
        let mtime_ns = meta
            .modified()
            .ok()
            .and_then(|t| t.duration_since(std::time::UNIX_EPOCH).ok())
            .map(|d| d.as_nanos() as u64)
            .unwrap_or(0);
        let known = known_by_path.binary_search_by(|k| k.path.cmp(recorded_path));
        let hash = match known {
            Ok(i) if known_by_path[i].size == size && known_by_path[i].mtime_ns == mtime_ns => {
                known_by_path[i].hash
            }
            _ => hash_file_content64(mem, file)
                .map_err(|e| anyhow::anyhow!("failed to read {file}: {e}"))?,
        };
        out.push_grow(mem, StampFile { path: recorded_path, size, mtime_ns, hash });
    }
    Ok(())
}

fn generate_stamp_text<Tag>(
    mem: &mut Mem<Tag>,
    header: MStr<Tag>,
    tracked_paths: &[&str],
    inputs: &[StampFile],
    outputs: &[StampFile],
) -> MStr<Tag> {
    fn write_stamp_files(
        w: &mut impl std::fmt::Write,
        label: &str,
        files: &[StampFile],
    ) -> std::fmt::Result {
        for f in files {
            writeln!(w, "{label}: {} {} {} {:016x}", f.path, f.size, f.mtime_ns, f.hash)?;
        }
        Ok(())
    }
    mem.format_with(&(), &(), |w, _, _| {
        use std::fmt::Write;
        w.write_str(header.as_str())?;
        for path in tracked_paths {
            writeln!(w, "input: {path}")?;
        }
        write_stamp_files(w, "input-file", inputs)?;
        write_stamp_files(w, "output-file", outputs)
    })
}

fn drop_declared_outputs<Tag>(
    idents: &IdentPool,
    req: &SetupRequest,
    inputs: &mut List<StampFile, Tag>,
) {
    let module_dir = Path::new(idents.get_string(req.module_dir));
    inputs.retain(|input| {
        let path = Path::new(input.path);
        let path = path.strip_prefix(module_dir).unwrap_or(path);
        let path = path.strip_prefix(".").unwrap_or(path);
        !req.outputs.iter().any(|output| {
            let output = Path::new(idents.get_string(*output));
            path.starts_with(output.strip_prefix(".").unwrap_or(output))
        })
    });
}

/// every file under every declared output
fn collect_output_files_for_setup<Tag>(
    mem: &mut Mem<Tag>,
    idents: &IdentPool,
    req: &SetupRequest,
    known_by_path: &[StampFile],
) -> Result<List<StampFile, Tag>> {
    let module_dir = idents.get_string(req.module_dir);
    let mut files = mem.new_list(0);
    for output in &req.outputs {
        let output = idents.get_string(*output);
        collect_and_stamp_files(mem, module_dir, output, known_by_path, &mut files)?;
    }
    Ok(files)
}

fn collect_files_within_dir<Tag>(
    mem: &mut Mem<Tag>,
    dir: &str,
    out: &mut List<&'static str, Tag>,
) -> Result<()> {
    let entries = list_dir(mem, dir).map_err(|e| anyhow::anyhow!("failed to list {dir}: {e}"))?;
    for entry in entries.iter() {
        if entry.name == OUT_DIR_NAME {
            continue;
        }
        if !entry.is_utf8 {
            bail!("file name is not valid UTF-8: {dir}/{}", entry.name);
        }
        let path = kpath::join_str_tmp(mem, dir, entry.name).as_str();
        let (is_file, is_dir) = if entry.is_file || entry.is_dir {
            (entry.is_file, entry.is_dir)
        } else {
            match fs::metadata(Path::new(path)) {
                Ok(meta) => (meta.is_file(), meta.is_dir()),
                Err(_) => (false, false),
            }
        };
        if is_file {
            out.push_grow(mem, path);
        } else if is_dir {
            collect_files_within_dir(mem, path, out)?;
        } else {
            bail!("'{path}' is neither a file nor a folder");
        }
    }
    Ok(())
}

/// Advisory lock so concurrent compiles (LSP background + CLI) can't run a
/// module's setup twice; released when the file handle drops
struct SetupLock {
    _file: File,
}

impl SetupLock {
    fn acquire(path: &str) -> Result<SetupLock> {
        let file = File::create(Path::new(path))
            .map_err(|e| anyhow::anyhow!("failed to create setup lock {path}: {e}"))?;
        let rc = unsafe { libc::flock(file.as_raw_fd(), libc::LOCK_EX) };
        if rc != 0 {
            bail!("failed to lock {path}: {}", std::io::Error::last_os_error());
        }
        Ok(SetupLock { _file: file })
    }
}

fn generate_stamp_header<Tag>(
    mem: &mut Mem<Tag>,
    idents: &IdentPool,
    req: &SetupRequest,
) -> MStr<Tag> {
    mem.format_with(idents, req, |w, idents, req| {
        use std::fmt::Write;
        writeln!(w, "k1-setup-stamp v8")?;
        writeln!(w, "target: {}", req.target.to_str())?;
        writeln!(w, "build: {:016x}", req.build_hash)?;
        writeln!(w, "params: {:016x}", req.params_hash)?;
        w.write_str("outputs: ")?;
        for (i, output) in req.outputs.iter().enumerate() {
            if i > 0 {
                w.write_str("|")?;
            }
            w.write_str(idents.get_string(*output))?;
        }
        w.write_str("\n")
    })
}

pub fn check_setup<Tag>(idents: &IdentPool, req: &SetupRequest, scratch: &mut Mem<Tag>) -> bool {
    let stamp_path =
        kpath::join_tmp(scratch, idents, req.module_dir, (OUT_DIR_NAME, ("setup", "stamp")));
    let Ok(text) = read_file(scratch, stamp_path.as_str()) else { return false };

    // parse the existing stamp
    let header = generate_stamp_header(scratch, idents, req);
    let Some(recorded_files) = text.strip_prefix(header.as_str()) else { return false };
    let mut tracked_paths: List<&str, Tag> = scratch.new_list(0);
    let mut recorded_inputs: List<StampFile, Tag> = scratch.new_list(0);
    let mut recorded_outputs: List<StampFile, Tag> = scratch.new_list(0);
    for line in recorded_files.lines() {
        if let Some(path) = line.strip_prefix("input: ") {
            tracked_paths.push_grow(scratch, path);
            continue;
        }
        let (recorded, rest) = if let Some(rest) = line.strip_prefix("input-file: ") {
            (&mut recorded_inputs, rest)
        } else if let Some(rest) = line.strip_prefix("output-file: ") {
            (&mut recorded_outputs, rest)
        } else {
            return false;
        };
        let mut fields = rest.rsplitn(4, ' ');
        let (Some(hash), Some(mtime_ns), Some(size), Some(path)) =
            (fields.next(), fields.next(), fields.next(), fields.next())
        else {
            return false;
        };
        let (Ok(hash), Ok(mtime_ns), Ok(size)) =
            (u64::from_str_radix(hash, 16), mtime_ns.parse::<u64>(), size.parse::<u64>())
        else {
            return false;
        };
        recorded.push_grow(scratch, StampFile { path, size, mtime_ns, hash });
    }

    // stamp the outputs and tracked inputs as they are now
    let known_outputs = sort_stamp_files_by_path(scratch, &recorded_outputs);
    let Ok(outputs) = collect_output_files_for_setup(scratch, idents, req, &known_outputs) else {
        return false;
    };
    let module_dir = idents.get_string(req.module_dir);
    let Ok(mut inputs) = restamp_files(scratch, module_dir, &tracked_paths, &recorded_inputs)
    else {
        return false;
    };
    drop_declared_outputs(idents, req, &mut inputs);
    if !stamp_files_match(&recorded_inputs, &inputs)
        || !stamp_files_match(&recorded_outputs, &outputs)
    {
        return false;
    }
    let current = generate_stamp_text(scratch, header, &tracked_paths, &inputs, &outputs);
    if text != current.as_str() {
        let _ = fs::write(Path::new(stamp_path.as_str()), current.as_str());
    }
    true
}

fn dump_checked_ir(k1: &mut TypedProgram) -> K1Result<()> {
    let roots = ir::get_program_roots(k1)?;
    let (reachable, _) = ir::compile_reachable(k1, &roots.functions)?;
    if let Err(e) = ir::dump_program_ir(k1, &reachable) {
        kbail!(k1, Span::NONE, "Failed to write the ir dump: {e}");
    }
    Ok(())
}

fn write_program_dump(p: &TypedProgram) {
    use std::io::Write;
    if let Ok(file) = File::create(format!("{}_module_dump.txt", p.program_name())) {
        let _ = write!(std::io::BufWriter::new(file), "{p}");
    }
}

fn write_idents_dump(p: &TypedProgram) -> std::io::Result<()> {
    use std::io::Write;
    let idents = &p.ast.idents;
    let path = format!("{}_idents_dump.txt", p.program_name());
    let mut out = std::io::BufWriter::new(File::create(&path)?);
    let count = idents.len();
    let content_bytes = idents.content_bytes();
    let avg = if count == 0 { 0.0 } else { content_bytes as f64 / count as f64 };
    writeln!(
        out,
        "; ident pool: {} strings, {} content bytes, avg len {:.1}",
        count, content_bytes, avg
    )?;

    let tmp = p.get_tmp_unsafe();
    let mark = tmp.mark();
    let mut by_len: TmpList<(StringId, &str)> = tmp.new_list(count as u32);
    for ident in idents.iter() {
        by_len.push(ident);
    }
    by_len.sort_unstable_by_key(|(id, s)| (std::cmp::Reverse(s.len()), *id));
    writeln!(out, "; 20 longest:")?;
    for (id, s) in by_len.iter().take(20) {
        let mut end = s.len().min(120);
        while !s.is_char_boundary(end) {
            end -= 1;
        }
        writeln!(out, ";   [{}] len={} {:?}", id, s.len(), &s[..end])?;
    }
    tmp.reset_to(mark);

    for (id, s) in idents.iter() {
        writeln!(out, "[{}] {:?}", id, s)?;
    }
    out.flush()?;
    eprintln!("Wrote ident pool dump to {path}");
    Ok(())
}

enum Planned {
    Plan(crate::plan::BuildPlan, HostProgram),
    Setup(Box<TypedProgram>),
}

fn plan_program(
    ast: &mut crate::parse::ParsedProgram,
    config: CompilerConfig,
    mut strings: Interner,
    request: &BuildRequest,
    lsp: &LspCompileOptions,
    is_dir: bool,
    module_name: StringId,
) -> std::result::Result<Planned, CompileProgramError> {
    use crate::plan::BuildPlan;
    let idents = &ast.idents;
    let src_path = idents.get_string(config.src_path);
    let k1_home = idents.get_string(config.k1_home);
    let is_setup = matches!(config.command, Command::Setup { .. });
    if !is_dir && !request.params.is_empty() {
        return Err(CompileProgramError::Build(format!("{src_path} has no params to set with -D")));
    }
    if !is_dir && !is_setup {
        let resolved = request
            .default
            .resolve(&mut strings)
            .map_err(|e| CompileProgramError::Build(e.to_string()))?;
        let primary = crate::plan::PlannedModule::primary(
            strings.intern(idents.get_string(module_name)),
            strings.intern(src_path),
            is_dir,
        );
        let plan =
            BuildPlan::trivial(strings, resolved, idents, &mut ast.tmp, k1_home, Some(primary));
        return Ok(Planned::Plan(plan, HostProgram::Absent));
    }
    let request_hash = request.hash(&strings, idents, &config);
    let plan_path =
        crate::plan::plan_cache_path(Path::new(idents.get_string(config.cache_dir)), request_hash);
    if !is_setup
        && config.tools.cache
        && let Some(plan) = BuildPlan::load(&plan_path, request_hash)
        && plan.is_fresh(idents, &mut ast.tmp, &lsp.source_overlay)
    {
        match lsp.host_mode {
            HostProgramMode::Discard => return Ok(Planned::Plan(plan, HostProgram::Absent)),
            HostProgramMode::Keep { inputs_hash: Some(held) } if held == plan.get_inputs_hash() => {
                return Ok(Planned::Plan(plan, HostProgram::Current));
            }
            HostProgramMode::Keep { .. } => {}
        }
    }
    let planned =
        crate::typer::host::plan_in_host(config, idents, strings, request, lsp, module_name);
    let (plan, host) = match planned {
        Ok(planned) => planned,
        Err(CompileProgramError::TyperFailure(host))
            if matches!(lsp.host_mode, HostProgramMode::Keep { .. }) && config.tools.cache =>
        {
            let Some(plan) = BuildPlan::load(&plan_path, request_hash) else {
                return Err(CompileProgramError::TyperFailure(host));
            };
            return Ok(Planned::Plan(plan, HostProgram::Built(host)));
        }
        Err(e) => return Err(e),
    };
    if is_setup {
        return Ok(Planned::Setup(host));
    }
    if config.tools.cache {
        let _ = plan.store(&plan_path, request_hash);
    }
    Ok(Planned::Plan(plan, HostProgram::Built(host)))
}

pub(crate) fn open_program(
    mut ast: crate::parse::ParsedProgram,
    config: CompilerConfig,
    mut plan: crate::plan::BuildPlan,
    lsp: LspCompileOptions,
    snapshot_count: usize,
) -> (TypedProgram, Vec<ModuleSources>) {
    let mut excludes: Vec<String> = Vec::with_capacity(plan.excludes().len());
    for exclude in plan.excludes() {
        excludes.push(plan.get(*exclude).to_string());
    }
    let excludes: Arc<[String]> = excludes.into();
    let mut sources: Vec<ModuleSources> = Vec::with_capacity(plan.modules().len());
    for (index, m) in plan.modules().iter().enumerate() {
        sources.push(spawn_module_sources_read(
            plan.get(m.path),
            m.is_dir,
            index == 0,
            &excludes,
            &lsp.source_overlay,
        ));
    }
    let settings = typer::snapshot::inputs_hash_from_settings(&ast.idents, &config, &plan);
    plan.push_inputs_hash(settings);
    let k1 = 'restore: {
        if config.tools.cache {
            // Restore the longest module prefix that has a cache entry
            for (index, module_sources) in sources.iter_mut().take(snapshot_count).enumerate() {
                let Ok(files) = module_sources.wait() else { break };
                let hash = typer::snapshot::module_inputs_hash(&plan, index, files);
                plan.push_inputs_hash(hash);
            }
            let clock = crate::clock::Clock::new();
            for index in (0..plan.inputs_hashes().len() - 1).rev() {
                let load_start = clock.raw();
                let cache_dir = Path::new(ast.idents.get_string(config.cache_dir));
                let path = crate::snap::cache_entry_path(cache_dir, index, settings);
                let Some(bytes) = crate::snap::cache_load(&path) else { continue };
                let load_end = clock.raw();
                let mut reader =
                    match crate::snap::SnapReader::new(&bytes, plan.inputs_hashes()[index + 1]) {
                        Ok(reader) => reader,
                        Err(e) => {
                            if config.tools.chatty {
                                eprintln!("ignoring cache entry: {e}");
                            }
                            continue;
                        }
                    };
                let tracked_inputs = TrackedInputs::restore(&mut reader);
                if !tracked_inputs.is_current(&mut ast.tmp) {
                    if config.tools.chatty {
                        eprintln!("ignoring cache entry: a tracked input changed");
                    }
                    continue;
                }
                plan.inputs_hashes.truncate(index as u32 + 2);
                let mut restored = TypedProgram::restore(
                    reader,
                    config,
                    &ast.idents,
                    plan,
                    tracked_inputs,
                    lsp,
                    (load_start, load_end),
                );
                let module_count = index as u32 + 1;
                restored.restored_module_count = module_count;
                let msg = format!(
                    "restored {module_count} modules from cache ({:.1}mb)",
                    bytes.len() as f64 / (1024.0 * 1024.0)
                );
                info!("{msg}");
                if config.tools.chatty {
                    eprintln!("{msg}");
                }
                break 'restore restored;
            }
        }
        plan.inputs_hashes.truncate(1);
        TypedProgram::new(ast, config, plan, lsp)
    };
    (k1, sources)
}

fn locate_k1_home(requested: Option<String>) -> std::result::Result<String, String> {
    let (home, origin) = if let Some(home) = requested {
        (PathBuf::from(home), "the compile request".to_string())
    } else if let Ok(home) = std::env::var("K1_HOME") {
        (PathBuf::from(home), "K1_HOME".to_string())
    } else {
        let current_exe = std::env::current_exe().unwrap();
        let exe_parent = current_exe.parent().unwrap();
        if exe_parent.ends_with("debug") {
            (std::env::current_dir().unwrap(), "the working directory of a debug k1".to_string())
        } else {
            let origin = format!("the location of the k1 binary {}", current_exe.display());
            (exe_parent.parent().unwrap().to_path_buf(), origin)
        }
    };
    let core_dir = home.join("modules").join("core");
    if !core_dir.is_dir() {
        return Err(format!(
            "k1 home {} came from {origin}, but has no modules/core.\nSet K1_HOME to the directory that holds modules/ (the repo root, for a k1 built from source).",
            home.display()
        ));
    }
    kpath::canonicalize_owned(&home)
        .map_err(|e| format!("k1 home {} is not usable: {e}", home.display()))
}

/// If `path` is a directory,
/// - compile all files in the directory.
/// - program name is the name of the directory.
///
/// If `path` is a file,
/// - compile that file only.
/// - program name is the name of the file.
pub fn compile_program(
    request: CompileRequest,
) -> std::result::Result<TypedProgram, CompileProgramError> {
    let CompileRequest { path, strings, build, tools, k1_home, lsp, tests } = request;
    #[cfg(feature = "profile")]
    let profiler_guard = if tools.profile {
        Some(
            pprof::ProfilerGuardBuilder::default()
                .frequency(9999)
                .blocklist(&["libc", "libgcc", "pthread", "vdso"])
                .build()
                .unwrap(),
        )
    } else {
        None
    };
    let clock_start = crate::clock::Clock::new().raw();

    let mut ast = crate::parse::ParsedProgram::make();
    let (src_path, submodule_dir) = resolve_src_path(&mut ast.tmp, &path, &lsp.source_overlay)
        .map_err(CompileProgramError::Build)?;
    let (is_dir, home_dir, module_name) = module_home_from_src_path(&src_path);
    let idents = &ast.idents;
    let (home_dir, module_name) = (idents.intern(home_dir), idents.intern(module_name));
    let src_path = idents.intern(&src_path);
    ast.name_id = module_name;

    let out_dir = kpath::join_id(&ast.idents, &mut ast.mem, home_dir, OUT_DIR_NAME);
    let out_dir_generated =
        kpath::join_id(&ast.idents, &mut ast.mem, out_dir, ("generated", module_name));
    let cache_dir = kpath::join_id(&ast.idents, &mut ast.mem, out_dir, crate::snap::CACHE_DIR_NAME);
    std::fs::create_dir_all(Path::new(ast.idents.get_string(out_dir_generated))).unwrap();

    let k1_home = locate_k1_home(k1_home).map_err(CompileProgramError::Build)?;
    if tools.chatty {
        eprintln!("using k1 home: {k1_home}");
    }
    let k1_home_id = ast.idents.intern(&k1_home);
    let config = CompilerConfig {
        src_path,
        home_dir,
        k1_home: k1_home_id,
        command: build.command,
        test: build.command.is_test() || tests.static_tests,
        out_dir,
        out_dir_generated,
        cache_dir,
        tools,
    };

    let _cwd = CwdGuard::enter(ast.idents.get_string(home_dir));

    let plan_start = crate::clock::Clock::new().raw();
    let (plan, host_program) =
        match plan_program(&mut ast, config, strings, &build, &lsp, is_dir, module_name)? {
            Planned::Plan(plan, host_program) => (plan, host_program),
            Planned::Setup(host) => return Ok(*host),
        };
    let plan_end = crate::clock::Clock::new().raw();
    if let Some(requested) = submodule_dir {
        let primary = plan.primary_id();
        let is_submodule = plan
            .modules()
            .iter()
            .any(|m| m.submodule_owner == Some(primary) && plan.get(m.path) == requested);
        if !is_submodule {
            return Err(CompileProgramError::Build(format!(
                "{requested} has no {} and is not a submodule of {}",
                crate::plan::BUILD_FILE_NAME,
                ast.idents.get_string(src_path)
            )));
        }
    }

    // The runtime test runner lives in std, so a no-std module can only run static tests
    let command = if config.command.is_test() && plan.config.no_std {
        if !tests.static_tests {
            return Err(CompileProgramError::Build(format!(
                "{} is no-std: it has no runtime test runner, so --skip-static leaves nothing to run",
                ast.idents.get_string(src_path)
            )));
        }
        Command::Check
    } else {
        config.command
    };
    let config =
        CompilerConfig { command, test: config.test || plan.editor.test_on_check, ..config };
    let snapshot_count = plan.modules().len() - 1;
    let (mut k1, sources) = open_program(ast, config, plan, lsp, snapshot_count);
    k1.trace.clock_start = clock_start;
    if k1.trace.profiling_mode {
        let kind = if matches!(host_program, HostProgram::Built(_)) {
            TraceKind::HostPlan
        } else {
            TraceKind::PlanCheck
        };
        k1.trace.record(kind, 0, None, plan_start, plan_end, 0, 0);
    }

    let loaded = k1.load_plan_modules(sources, snapshot_count);
    let keep_host_program = matches!(k1.lsp.host_mode, HostProgramMode::Keep { .. });
    if !keep_host_program && let HostProgram::Built(host) = &host_program {
        k1.adopt_program_messages(host);
    }
    match loaded {
        Err(e) => k1.report(e),
        Ok(()) => {
            #[cfg(debug_assertions)]
            k1.debug_snapshot_roundtrip();
        }
    }
    if keep_host_program {
        k1.host_program = host_program;
    }

    if !k1.lsp.completion {
        k1.write_emitted_sources(build.editor);
    }
    if tools.dump_module {
        write_program_dump(&k1);
    }
    if tools.dump_idents {
        let _ = write_idents_dump(&k1);
    }

    let host_ok = match &k1.host_program {
        HostProgram::Built(host) => host.error_count() == 0,
        HostProgram::Absent | HostProgram::Current => true,
    };
    let is_ok = k1.error_count() == 0 && host_ok;
    if !is_ok {
        return Err(CompileProgramError::TyperFailure(Box::new(k1)));
    };
    if config.command.is_test() || tests.static_tests {
        let tested = k1.collect_selected_tests(&tests.filter).and_then(|cases| {
            if tests.static_tests {
                k1.run_static_tests(&cases, tests.show_output);
            }
            if config.command.is_test() {
                k1.build_test_suite(&cases, tests.show_output)
            } else {
                Ok(())
            }
        });
        if let Err(e) = tested {
            k1.report(e);
            return Err(CompileProgramError::TyperFailure(Box::new(k1)));
        }
    }
    if tools.dump_ir && !config.command.codegens() {
        if let Err(e) = dump_checked_ir(&mut k1) {
            k1.report(e);
            return Err(CompileProgramError::TyperFailure(Box::new(k1)));
        }
    }

    let warning_count =
        k1.messages.borrow().iter().filter(|e| e.level == MessageLevel::Warn).count();
    if warning_count > 0 {
        k1.trace_clear();
        eprintln!("Completed with {} warnings", warning_count);
    }

    #[cfg(feature = "profile")]
    if let Some(profiler_guard) = profiler_guard {
        if let Ok(report) = profiler_guard.report().build() {
            let mut options = pprof::flamegraph::Options::default();
            options.min_width = 0.02;
            options.image_width = Some(3200);
            options.text_truncate_direction = pprof::flamegraph::TextTruncateDirection::Left;
            options.frame_height = 20;
            options.font_size = 10;

            let fname = format!("{}.svg", k1.program_name());
            eprintln!("Outputting profile flamegraph to {fname}");
            let file = File::create(fname).unwrap();
            options.reverse_stack_order = false;
            options.direction = pprof::flamegraph::Direction::Inverted;
            report.flamegraph_with_options(file, &mut options).unwrap();

            let fname_rev = format!("{}_reverse.svg", k1.program_name());
            let file_rev = File::create(fname_rev).unwrap();
            options.reverse_stack_order = true;
            options.direction = pprof::flamegraph::Direction::Straight;
            report.flamegraph_with_options(file_rev, &mut options).unwrap();
        }
    }

    Ok(k1)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LinkOutputKind {
    Executable,
    Dylib,
}

fn get_static_lib_path(tmp: &mut Mem<MemTmp>, plan: &BuildPlan, lib: PlannedLib) -> MStr<MemTmp> {
    let (dir, name) = (plan.get(lib.dir), plan.get(lib.name));
    let target = plan.config.target;
    let (target_sep, target_suffix) = match target.platform() {
        Platform::PosixLinux if name == "k1rt" => ("-", target.to_str()),
        _ if target.arch() == Arch::Wasm => ("-", "wasm"),
        _ => ("", ""),
    };
    let filc_suffix = if plan.config.filc { "-filc" } else { "" };
    tmp.format_str(format_args!("{dir}/lib{name}{target_sep}{target_suffix}{filc_suffix}.a"))
}

fn push_module_lib_args(
    tmp: &mut Mem<MemTmp>,
    plan: &BuildPlan,
    args: &mut TmpList<MStr<MemTmp>>,
) -> Result<()> {
    let target = plan.config.target;
    for module in plan.modules() {
        for lib in plan.mem.getn(module.libs) {
            let name = plan.get(lib.name);
            let arg = match (lib.kind, target.platform()) {
                (LibKind::Static, _) => get_static_lib_path(tmp, plan, *lib),
                (LibKind::System, Platform::PosixLinux | Platform::PosixMacos) => {
                    tmp.format_str(format_args!("-l{name}"))
                }
                (LibKind::Dynamic, platform @ (Platform::PosixLinux | Platform::PosixMacos)) => {
                    tmp.push_str(plan.get_dylib_path(*lib, platform))
                }
                (LibKind::Framework, Platform::PosixMacos) => {
                    args.push_grow(tmp, "-framework".into());
                    tmp.push_str(name)
                }
                (kind, _) => bail!(
                    "{} cannot link {} library '{name}' of module '{}'",
                    target.to_str(),
                    kind.to_str(),
                    plan.get(module.name)
                ),
            };
            args.push_grow(tmp, arg);
        }
        for link_arg in plan.mem.getn(module.link_args) {
            let arg = tmp.push_str(plan.get(*link_arg));
            args.push_grow(tmp, arg);
        }
    }
    Ok(())
}

unsafe extern "C" {
    fn k1_lld_link(args: *const *const std::ffi::c_char, num_args: usize) -> i32;
}

fn make_c_compiler_command(target: Target) -> Result<std::process::Command> {
    let cc = std::env::var("CC").unwrap_or_default();
    let mut words = cc.split_whitespace();
    let Some(program) = words.next() else {
        if target != HOST_TARGET {
            bail!("linking for {} needs CC set to a C compiler for that target", target.to_str());
        }
        return Ok(std::process::Command::new("cc"));
    };
    let mut cmd = std::process::Command::new(program);
    cmd.args(words);
    Ok(cmd)
}

fn command_status(cmd: &mut std::process::Command) -> Result<std::process::ExitStatus> {
    let program = cmd.get_program().to_string_lossy().into_owned();
    cmd.status().map_err(|e| match e.kind() {
        std::io::ErrorKind::NotFound => {
            anyhow::anyhow!("`{program}` is not installed or not on PATH")
        }
        _ => anyhow::anyhow!("failed to run `{program}`: {e}"),
    })
}

pub fn write_linked_output(
    k1: &TypedProgram,
    module_name: &str,
    objects: &[String],
    extra_options: &[&str],
    kind: LinkOutputKind,
) -> Result<()> {
    let target = k1.plan.config.target;
    let idents = &k1.ast.idents;
    let out_dir = k1.config.out_dir;
    let sanitize = k1.plan.config.sanitize;
    let filc = k1.plan.config.filc;

    let out_name = match kind {
        LinkOutputKind::Executable => {
            kpath::join_tmp(k1.get_tmp_unsafe(), idents, out_dir, module_name)
        }
        LinkOutputKind::Dylib => kpath::join_tmp(
            k1.get_tmp_unsafe(),
            idents,
            out_dir,
            format_args!("lib{module_name}.{}", target.platform().dylib_ext()),
        ),
    };

    if target.arch() == Arch::Wasm {
        let tmp = k1.get_tmp_unsafe();
        let mut ld_args: TmpList<MStr<MemTmp>> = tmp.new_list(0);
        ld_args.extend_grow(tmp, &["wasm-ld".into(), "-mwasm64".into()]);
        for object in objects {
            let arg = tmp.push_str(object);
            ld_args.push_grow(tmp, arg);
        }
        push_module_lib_args(tmp, &k1.plan, &mut ld_args)?;
        // stack-first makes null (0) deref trap
        ld_args
            .extend_grow(tmp, &["--stack-first".into(), "-z".into(), "stack-size=8388608".into()]);
        for option in extra_options {
            let arg = tmp.push_str(option);
            ld_args.push_grow(tmp, arg);
        }
        ld_args.extend_grow(tmp, &["-o".into(), out_name]);
        if crate::get_thread_limit() == 1 {
            ld_args.push_grow(tmp, "--threads=1".into());
        }

        // === our linked-in lld; args[0] names its flavor ===
        let mut ptrs: TmpList<*const std::ffi::c_char> = tmp.new_list(ld_args.len() as u32);
        for arg in ld_args.iter() {
            log::debug!("wasm-ld arg: {arg}");
            ptrs.push(tmp.format_str(format_args!("{arg}\0")).as_str().as_ptr().cast());
        }
        let code = unsafe { k1_lld_link(ptrs.as_ptr(), ptrs.len()) };
        if code != 0 {
            bail!("linking {out_name}: wasm-ld failed with code {code}");
        }
        return Ok(());
    }

    // === posix targets link through the C compiler, Fil-C through its own clang ===
    let mut build_cmd = if filc {
        let filc_home = std::env::var("K1_FILC").map(PathBuf::from).map_err(|_| {
            anyhow::anyhow!("--filc requires K1_FILC to point at a Fil-C installation")
        })?;
        let mut cmd = std::process::Command::new(filc_home.join("build/bin/clang"));
        cmd.arg("-O2");
        cmd
    } else {
        make_c_compiler_command(target)?
    };
    match target.platform() {
        Platform::PosixMacos => {
            build_cmd.arg(format!("-mmacosx-version-min={}", MAC_SDK_VERSION));
            if k1.plan.config.optimize {
                build_cmd.arg("-O3");
            } else if k1.plan.config.debug {
                build_cmd.arg("-O0");
            }
            if kind == LinkOutputKind::Dylib {
                build_cmd.arg("-dynamiclib");
                build_cmd.arg(format!("-Wl,-install_name,@rpath/lib{module_name}.dylib"));
                build_cmd.arg(format!(
                    "-Wl,-exported_symbols_list,{}",
                    build_export_list_file_path(k1, module_name)
                ));
            }
        }
        Platform::PosixLinux => {
            if kind == LinkOutputKind::Dylib {
                build_cmd.arg("-shared");
                build_cmd.arg(format!(
                    "-Wl,--version-script={}",
                    build_version_script_file_path(k1, module_name)
                ));
            }
        }
        Platform::Wasi | Platform::Bare => unreachable!(),
    }
    if sanitize {
        build_cmd.arg("-fsanitize=address,undefined");
    }

    // Our actual compiled k1 code!
    build_cmd.args(objects);

    // Each module's libs, then its raw link args
    let tmp = k1.get_tmp_unsafe();
    let mut lib_args = tmp.new_list(0);
    push_module_lib_args(tmp, &k1.plan, &mut lib_args)?;
    for arg in lib_args.iter() {
        build_cmd.arg(arg.as_str());
    }

    // libm is part of libSystem on darwin but a separate library on linux, and
    // it has to come after the objects and archives that reference it
    build_cmd.arg("-lm");

    build_cmd.args(extra_options);

    build_cmd.arg("-o");
    build_cmd.arg(out_name.as_str());

    log::debug!("Build Command: {:?}", build_cmd);
    let build_status = command_status(&mut build_cmd)?;

    if !build_status.success() {
        eprintln!("Build failed!");
        bail!("linking {out_name} failed");
    }
    Ok(())
}

fn build_export_list_file_path(k1: &TypedProgram, module_name: &str) -> MStr<MemTmp> {
    kpath::join_tmp(
        k1.get_tmp_unsafe(),
        &k1.ast.idents,
        k1.config.out_dir,
        format_args!("{module_name}.exports"),
    )
}

fn build_version_script_file_path(k1: &TypedProgram, module_name: &str) -> MStr<MemTmp> {
    kpath::join_tmp(
        k1.get_tmp_unsafe(),
        &k1.ast.idents,
        k1.config.out_dir,
        format_args!("{module_name}.version"),
    )
}

pub fn write_library_export_files(k1: &TypedProgram, module_name: &str) -> Result<()> {
    let tmp = k1.get_tmp_unsafe();
    let mut symbols: TmpList<MStr<MemTmp>> = tmp.new_list(0);
    for (_, function) in k1.function_iter() {
        if function.linkage.is_exported() {
            let symbol = function.linkage.link_symbol(function.name).unwrap();
            let symbol = tmp.push_str(k1.ident_str(symbol));
            symbols.push_grow(tmp, symbol);
        }
    }
    for global_id in k1.globals.iter_ids() {
        let global = k1.globals.get(global_id);
        if global.linkage.is_exported() {
            let symbol = tmp.push_str(k1.global_link_symbol(global));
            symbols.push_grow(tmp, symbol);
        }
    }
    symbols.sort_unstable_by(|a, b| a.as_str().cmp(b.as_str()));

    let write_symbols = |path: MStr<MemTmp>, start: &str, prefix: &str, suffix: &str, end: &str| {
        let text = k1.get_tmp_unsafe().format_with(&(), &(), |w, _, _| {
            use std::fmt::Write;
            w.write_str(start)?;
            for symbol in symbols.iter() {
                write!(w, "{prefix}{symbol}{suffix}")?;
            }
            w.write_str(end)
        });
        std::fs::write(path.as_str(), text.as_str())
            .map_err(|e| anyhow::anyhow!("Failed to write {path}: {e}"))
    };
    let list_path = build_export_list_file_path(k1, module_name);
    match k1.plan.config.target.platform() {
        Platform::PosixMacos => write_symbols(list_path, "", "_", "\n", "")?,
        Platform::PosixLinux => {
            write_symbols(list_path, "", "", "\n", "")?;
            let script_path = build_version_script_file_path(k1, module_name);
            write_symbols(script_path, "{ global:\n", "", ";\n", "local: *; };\n")?;
        }
        Platform::Wasi | Platform::Bare => {
            bail!("library output is not supported on {}", k1.plan.config.target.to_str())
        }
    }
    Ok(())
}

pub fn write_library_archive(
    k1: &TypedProgram,
    module_name: &str,
    objects: &[String],
) -> Result<()> {
    let target = k1.plan.config.target;
    let idents = &k1.ast.idents;
    let out_dir = k1.config.out_dir;

    let combined_name =
        kpath::join_tmp(k1.get_tmp_unsafe(), idents, out_dir, format_args!("lib{module_name}.o"));
    let archive_name =
        kpath::join_tmp(k1.get_tmp_unsafe(), idents, out_dir, format_args!("lib{module_name}.a"));

    let mut ld_cmd = std::process::Command::new("ld");
    ld_cmd.arg("-r");
    ld_cmd.args(objects);
    for module in k1.plan.modules() {
        for lib in k1.plan.mem.getn(module.libs) {
            if lib.kind == LibKind::Static {
                ld_cmd.arg(get_static_lib_path(k1.get_tmp_unsafe(), &k1.plan, *lib).as_str());
            }
        }
    }
    match target.platform() {
        Platform::PosixMacos => {
            ld_cmd.arg("-exported_symbols_list");
            ld_cmd.arg(build_export_list_file_path(k1, module_name).as_str());
        }
        Platform::PosixLinux => {}
        Platform::Wasi | Platform::Bare => {
            bail!("static library output is not supported on {}", target.to_str())
        }
    }
    ld_cmd.arg("-o");
    ld_cmd.arg(combined_name.as_str());
    log::debug!("Partial link Command: {:?}", ld_cmd);
    if !command_status(&mut ld_cmd)?.success() {
        bail!("partial link of {combined_name} failed");
    }

    if target.platform() == Platform::PosixLinux {
        let mut objcopy_cmd = std::process::Command::new("objcopy");
        objcopy_cmd
            .arg(format!("--keep-global-symbols={}", build_export_list_file_path(k1, module_name)));
        objcopy_cmd.arg(combined_name.as_str());
        log::debug!("Localize Command: {:?}", objcopy_cmd);
        if !command_status(&mut objcopy_cmd)?.success() {
            bail!("objcopy localize of {combined_name} failed");
        }
    }

    let _ = std::fs::remove_file(archive_name.as_str());
    let mut ar_cmd = std::process::Command::new("ar");
    ar_cmd.arg("rcs");
    ar_cmd.arg(archive_name.as_str());
    ar_cmd.arg(combined_name.as_str());
    log::debug!("Archive Command: {:?}", ar_cmd);
    if !command_status(&mut ar_cmd)?.success() {
        bail!("archiving {archive_name} failed");
    }
    Ok(())
}

fn report_codegen_error(k1: &TypedProgram, e: K1Message) -> anyhow::Error {
    let use_color = std::io::stderr().is_terminal();
    write_source_location(
        &mut std::io::stderr(),
        &k1.ast,
        e.span,
        MessageLevel::Error,
        6,
        Some(k1.ident_str(e.message)),
        use_color,
    )
    .unwrap();
    write_program_dump(k1);
    k1.anyhow_from_message(e)
}

fn cg_error_to_message(k1: &TypedProgram, e: CgError) -> K1Message {
    let message_string = k1.ast.idents.intern(e.message);
    k1.make_error(message_string, e.span)
}

pub fn codegen_module(ctx: &Context, k1: &mut TypedProgram) -> Result<()> {
    // Ns-driven, not fn-driven: a reload ns holding only globals still gets a dylib
    let mut reload_nss: Vec<NamespaceId> = vec![];
    for (ns_id, ns) in k1.namespaces.iter() {
        if ns.reload {
            reload_nss.push(ns_id);
        }
    }
    if !reload_nss.is_empty() && k1.plan.config.filc {
        bail!("@reload ns is not supported under --filc");
    }
    if !k1.plan.is_executable() {
        if !reload_nss.is_empty() {
            bail!("@reload ns requires an executable host module");
        }
        if k1.plan.config.filc {
            bail!("library output is not supported under --filc");
        }
    }
    for ns_id in &reload_nss {
        let frame = k1.trace_push(TraceKind::ReloadDylib, ns_id.as_u32(), 0);
        let written = write_reload_dylib(ctx, k1, *ns_id);
        k1.trace_pop(frame);
        written?;
    }

    let mut module_name = k1.program_name().to_string();
    if k1.config.command.is_test() {
        module_name.push_str("_test");
    };
    let prepare_frame = k1.trace_push(TraceKind::CodegenPrepare, 0, 0);
    let prepared = Cg::prepare_host(k1);
    if let Ok(roots) = &prepared {
        k1.trace.set_top_count(roots.reachable.len() as u64);
    }
    k1.trace_pop(prepare_frame);
    let roots = match prepared {
        Ok(roots) => roots,
        Err(e) => match k1.error_count() {
            0 => anyhow::bail!(report_codegen_error(k1, e)),
            _ => anyhow::bail!(k1.failure_summary()),
        },
    };
    if k1.config.tools.dump_ir {
        ir::dump_program_ir(k1, &roots.reachable)?;
    }
    let is_host_native = k1.plan.config.target == HOST_TARGET;
    let object_is_artifact = !k1.plan.is_executable() && !is_host_native
        || k1.plan.config.target.platform() == Platform::Bare;
    let objects =
        write_unit_artifacts(ctx, k1, &roots, CgKind::Host, &module_name, object_is_artifact)?;

    if k1.plan.is_executable() {
        if k1.plan.config.target.platform() == Platform::Bare {
            bail!("bare targets emit objects only, not executables");
        }
        // Ensure host globals are visible to dlopen'd reload dylibs
        let link_options: &[&str] = if reload_nss.is_empty() {
            &[]
        } else {
            match k1.plan.config.target.platform() {
                Platform::PosixMacos => &["-Wl,-export_dynamic"],
                Platform::PosixLinux => &["-rdynamic"],
                Platform::Wasi | Platform::Bare => {
                    bail!("@reload ns is not supported on {}", k1.plan.config.target.to_str())
                }
            }
        };
        let frame = k1.trace_push(TraceKind::Link, 0, 0);
        let linked = write_linked_output(
            k1,
            &module_name,
            &objects,
            link_options,
            LinkOutputKind::Executable,
        );
        k1.trace_pop(frame);
        linked?;
    } else if is_host_native {
        write_library_export_files(k1, &module_name)?;
        let frame = k1.trace_push(TraceKind::Link, 0, 0);
        let linked = write_linked_output(k1, &module_name, &objects, &[], LinkOutputKind::Dylib);
        k1.trace_pop(frame);
        linked?;
        let frame = k1.trace_push(TraceKind::Archive, 0, 0);
        let archived = write_library_archive(k1, &module_name, &objects);
        k1.trace_pop(frame);
        archived?;
    }

    Ok(())
}

pub fn report_static_tests(k1: &TypedProgram) -> bool {
    let mut failed = 0;
    let mut total = std::time::Duration::ZERO;
    for result in &k1.test_results {
        total += result.elapsed;
        let millis = result.elapsed.as_secs_f64() * 1000.0;
        let name = k1.ident_str(result.name);
        if result.failed {
            failed += 1;
            let (source, line) = k1.get_span_location(result.span);
            println!(
                "FAIL {name} at {}:{} ({millis:.1}ms)",
                source.filename_str(&k1.ast.idents),
                line.line_number(),
            );
        } else {
            println!("ok   {name} ({millis:.1}ms)");
        }
        let output = k1.ident_str(result.output).trim_end();
        if !output.is_empty() {
            println!("{output}");
        }
    }
    println!(
        "{} static test results: {} passed, {failed} failed ({:.1}ms)",
        k1.program_name(),
        k1.test_results.len() - failed,
        total.as_secs_f64() * 1000.0
    );
    failed == 0
}

pub fn report_trace(k1: &TypedProgram) {
    k1.trace_clear();
    if k1.config.tools.chatty {
        k1.print_trace_summary(&mut std::io::stderr()).unwrap();
    }
    if k1.config.tools.dump_trace {
        let out_dir = k1.ast.idents.get_string(k1.config.out_dir);
        let path = format!("{out_dir}/{}_trace.folded", k1.program_name());
        let written = std::fs::File::create(&path).and_then(|file| {
            let mut out = std::io::BufWriter::new(file);
            k1.write_trace_folded(&mut out)
        });
        match written {
            Ok(()) => eprintln!("wrote trace to {path}"),
            Err(e) => eprintln!("failed to write trace to {path}: {e}"),
        }
    }
}

fn report_cg(k1: &TypedProgram, e: CgError) -> anyhow::Error {
    report_codegen_error(k1, cg_error_to_message(k1, e))
}

fn record_unit_timings(k1: &mut TypedProgram, root: Option<FrameId>, timings: &[UnitTiming]) {
    for t in timings {
        let unit = k1.trace.record(
            TraceKind::Codegen,
            t.index as u32,
            root,
            t.clock_start,
            t.clock_end,
            t.fn_count as u64,
            0,
        );
        k1.trace.record(
            TraceKind::LlvmPasses,
            t.index as u32,
            Some(unit),
            t.clock_generated,
            t.clock_passed,
            0,
            0,
        );
        k1.trace.record(
            TraceKind::LlvmEmit,
            t.index as u32,
            Some(unit),
            t.clock_passed,
            t.clock_end,
            0,
            0,
        );
    }
}

fn write_unit_artifacts(
    ctx: &Context,
    k1: &mut TypedProgram,
    roots: &CodegenRoots,
    kind: CgKind,
    module_name: &str,
    object_is_artifact: bool,
) -> Result<Vec<String>> {
    const MAX_UNITS: usize = 32;
    let out_dir = k1.ast.idents.get_string(k1.config.out_dir).to_string();
    // Under --filc, Fil-C's clang runs the whole optimization pipeline
    let optimize_ir = k1.plan.config.optimize && !k1.plan.config.filc;
    let pipeline = if optimize_ir {
        Pipeline::O3
    } else if k1.plan.config.debug {
        Pipeline::None
    } else {
        Pipeline::Dev
    };
    let single_file = k1.plan.config.filc
        || k1.config.tools.emit_llvm
        || object_is_artifact
        || crate::get_thread_limit() == 1;
    let object_path = |i: usize| format!("{out_dir}/{module_name}.{i}.o");
    let output = if single_file {
        UnitOutput::Bitcode(Pipeline::None)
    } else if optimize_ir {
        UnitOutput::Bitcode(Pipeline::ThinLtoPreLink)
    } else {
        UnitOutput::Object(pipeline)
    };
    let local_copies_enabled = matches!(output, UnitOutput::Bitcode(Pipeline::ThinLtoPreLink));
    let (plans, local_copies) =
        Cg::plan_units(k1, &roots.reachable, MAX_UNITS, local_copies_enabled);
    let unit_count = plans.len();

    let codegen_frame = k1.trace_push(TraceKind::Codegen, unit_count as u32, 0);
    let generated = {
        let k1: &TypedProgram = k1;
        Cg::codegen_units(k1, roots, plans, &local_copies, kind, output, object_path)
            .map_err(|e| report_cg(k1, e))
    };
    if let Ok((_, timings)) = &generated {
        record_unit_timings(k1, codegen_frame, timings);
    }
    k1.trace_pop(codegen_frame);
    let (artifacts, _) = generated?;

    if single_file {
        let merged = Cg::merge_units(ctx, module_name, &artifacts).map_err(|e| report_cg(k1, e))?;
        let machine = Cg::make_target_machine(k1);
        let passes_frame = k1.trace_push(TraceKind::LlvmPasses, 0, 0);
        codegen_llvm::run_passes(&merged, &machine, pipeline);
        k1.trace_pop(passes_frame);
        if k1.plan.config.filc {
            let ll_path = format!("{out_dir}/{module_name}.ll");
            std::fs::write(Path::new(&ll_path), codegen_llvm::llvm_ir_text_filc(&merged))
                .map_err(|e| anyhow::anyhow!("Failed to write {ll_path}: {e}"))?;
            return Ok(vec![ll_path]);
        }
        if k1.config.tools.emit_llvm {
            let ll_path = format!("{out_dir}/{module_name}.ll");
            std::fs::write(Path::new(&ll_path), merged.print_to_string().to_string())
                .map_err(|e| anyhow::anyhow!("Failed to write {ll_path}: {e}"))?;
        }
        let path = format!("{out_dir}/{module_name}.o");
        let emit_frame = k1.trace_push(TraceKind::LlvmEmit, 0, 0);
        let emitted = codegen_llvm::emit_object(&merged, &machine, &path);
        k1.trace_pop(emit_frame);
        emitted.map_err(|e| report_cg(k1, e))?;
        return Ok(vec![path]);
    }

    let mut paths: Vec<String> = Vec::with_capacity(unit_count);
    for i in 0..unit_count {
        paths.push(object_path(i));
    }
    if optimize_ir {
        let frame = k1.trace_push(TraceKind::Thinlto, unit_count as u32, 0);
        let linked = Cg::thinlto_codegen(k1, &artifacts, &paths);
        k1.trace_pop(frame);
        linked.map_err(|e| report_cg(k1, e))?;
    }
    Ok(paths)
}

/// Codegens and links one reloadable ns's dylib:
/// `.k1-out/<program>.<ns>.<dylib|so>` beside the executable
fn write_reload_dylib(ctx: &Context, k1: &mut TypedProgram, ns_id: NamespaceId) -> Result<()> {
    let ns_name = k1.ident_str(k1.namespaces.get(ns_id).name).to_string();
    let module_name = k1.program_name().to_string();
    let platform = k1.plan.config.target.platform();
    let unit_name = format!("{module_name}.{ns_name}");

    let prepare_frame = k1.trace_push(TraceKind::CodegenPrepare, ns_id.as_u32(), 0);
    let prepared = Cg::prepare_dylib(k1, ns_id);
    if let Ok(roots) = &prepared {
        k1.trace.set_top_count(roots.reachable.len() as u64);
    }
    k1.trace_pop(prepare_frame);
    let roots = match prepared {
        Ok(roots) => roots,
        Err(e) => anyhow::bail!(report_codegen_error(k1, e)),
    };
    let objects =
        write_unit_artifacts(ctx, k1, &roots, CgKind::ReloadDylib(ns_id), &unit_name, false)?;
    let k1: &TypedProgram = k1;

    let out_dir = k1.ast.idents.get_string(k1.config.out_dir);
    let dylib_ext = platform.dylib_ext();
    let dylib_path = format!("{out_dir}/{unit_name}.{dylib_ext}");
    let mut link_cmd = make_c_compiler_command(k1.plan.config.target)?;
    match platform {
        Platform::PosixMacos => {
            link_cmd.arg(format!("-mmacosx-version-min={}", MAC_SDK_VERSION));
            link_cmd.arg("-dynamiclib");
            link_cmd.arg("-undefined").arg("dynamic_lookup");
        }
        Platform::PosixLinux => {
            link_cmd.arg("-shared");
        }
        Platform::Wasi | Platform::Bare => unreachable!(),
    }
    // A running app watches this path; link to the side and rename into place so
    let staged_path = format!("{dylib_path}.staged");
    link_cmd.args(&objects);
    link_cmd.arg("-o");
    link_cmd.arg(&staged_path);
    log::debug!("Reload dylib link command: {:?}", link_cmd);
    if !command_status(&mut link_cmd)?.success() {
        let _ = std::fs::remove_file(&staged_path);
        bail!("linking reload dylib {dylib_path} failed");
    }
    std::fs::rename(&staged_path, &dylib_path)
        .map_err(|e| anyhow::anyhow!("Failed to publish reload dylib {dylib_path}: {e}"))?;
    Ok(())
}

// Eventually, we want to return output and exit code to the application
pub fn run_compiled_program(
    idents: &IdentPool,
    target: Target,
    out_dir: StringId,
    program_home_dir: StringId,
    module_name: &str,
    is_test: bool,
    program_args: &[String],
) -> Option<i32> {
    let exe_path = kpath::join_pathbuf(
        idents,
        out_dir,
        format_args!("{}{}", module_name, if is_test { "_test" } else { "" }),
    );
    let mut run_cmd = if target.platform() == Platform::Wasi {
        let mut cmd = std::process::Command::new("wasmtime");
        cmd.args(["run", "-W", "memory64"]);
        cmd.arg(exe_path);
        cmd
    } else {
        std::process::Command::new(exe_path)
    };
    run_cmd.args(program_args);
    run_cmd.current_dir(idents.get_string(program_home_dir));
    log::debug!("Run Command: {:?}", run_cmd);
    let run_status = match run_cmd.status() {
        Ok(status) => status,
        Err(e) => {
            error!("failed to run `{}`: {e}", run_cmd.get_program().to_string_lossy());
            return None;
        }
    };

    match run_status.code() {
        Some(code) => {
            if code != 0 {
                error!("{} exited with code: {}", module_name, code);
            }
            Some(code)
        }
        None => {
            error!("{} was terminated with signal: {:?}", module_name, run_status.signal());
            None
        }
    }
}

#[cfg(test)]
pub(crate) mod test_support {
    use super::*;

    pub(crate) fn set_home() {
        static SET_HOME: std::sync::Once = std::sync::Once::new();
        SET_HOME.call_once(|| unsafe {
            std::env::set_var("K1_HOME", env!("CARGO_MANIFEST_DIR"));
        });
    }

    pub(crate) fn compile_source(name: &str, source: &str) -> TypedProgram {
        set_home();
        let dir = std::env::temp_dir().join(format!("k1_{name}_{}", std::process::id()));
        fs::create_dir_all(&dir).unwrap();
        let app = dir.join("app.k1");
        fs::write(&app, source).unwrap();
        let mut request = CompileRequest::new(app, Command::Check);
        request.build.default.no_std = true;
        request.tools.cache = false;
        compile_program(request).ok().expect("compile must succeed")
    }

    pub(crate) fn function_named(k1: &TypedProgram, name: &str) -> crate::typer::FunctionId {
        for (function_id, function) in k1.function_iter() {
            if k1.ident_str(function.name) == name {
                return function_id;
            }
        }
        panic!("no function named {name}")
    }
}

#[cfg(test)]
mod compiler_test {
    use super::test_support::set_home;
    use super::*;

    fn check(file: &Path) -> CompileRequest {
        let mut request = CompileRequest::new(file.to_path_buf(), Command::Check);
        request.build.default.no_std = true;
        request
    }

    fn program_of(result: std::result::Result<TypedProgram, CompileProgramError>) -> TypedProgram {
        match result {
            Ok(program) => program,
            Err(CompileProgramError::TyperFailure(program)) => *program,
            Err(CompileProgramError::Build(message)) => panic!("{message}"),
        }
    }

    fn snapshot_count(cache_dir: &Path) -> usize {
        let mut n = 0;
        for entry in fs::read_dir(cache_dir).unwrap() {
            if entry.unwrap().path().extension().is_some_and(|e| e == "snap") {
                n += 1;
            }
        }
        n
    }

    #[test]
    fn disk_cache_restores_deps_when_primary_fails() {
        set_home();
        let dir =
            std::env::temp_dir().join(format!("k1_disk_cache_deps_test_{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        let app = dir.join("app");
        let lib = app.join("deps").join("lib");
        fs::create_dir_all(&lib).unwrap();
        fs::write(
            app.join("build.k1"),
            "fn module(): k1/module { .0 | .{ depend = [\"./deps/lib\"] } }\n",
        )
        .unwrap();
        fs::write(lib.join("lib.k1"), "fn one(): i32 { 1 }\n").unwrap();
        let main = app.join("main.k1");
        fs::write(&main, "fn main(): i32 { \"not an int\" }\n").unwrap();

        let cold = compile_program(check(&app));
        assert!(cold.is_err(), "the broken app must fail typechecking");
        let cold = program_of(cold);
        assert_eq!(cold.restored_module_count, 0, "first compile has nothing to restore");
        let cache_dir = cold.cache_dir().to_path_buf();
        let stored = snapshot_count(&cache_dir);

        let warm = program_of(compile_program(check(&app)));
        assert_eq!(warm.restored_module_count, 2, "a still-broken app restores core, lib");
        assert_eq!(snapshot_count(&cache_dir), stored, "a restored run stores nothing new");

        fs::write(&main, "fn main(): i32 { lib/one() }\n").unwrap();
        let fixed = compile_program(check(&app)).ok().expect("fixed app must succeed");
        assert_eq!(fixed.restored_module_count, 2, "the fixed app restores core, lib");

        let warm = compile_program(check(&app)).ok().expect("warm compile must succeed");
        assert_eq!(
            warm.restored_module_count, 2,
            "unchanged input restores core, lib; the app is never snapshotted"
        );

        for body in ["lib/one() + 1", "lib/one() + 2"] {
            fs::write(&main, format!("fn main(): i32 {{ {body} }}\n")).unwrap();
            let edited = compile_program(check(&app)).ok().expect("edited compile must succeed");
            assert_eq!(edited.restored_module_count, 2, "an edited app restores core, lib");
            assert_eq!(snapshot_count(&cache_dir), stored, "editing the app stores nothing");
        }

        fs::write(lib.join("lib.k1"), "fn one(): i32 { 2 }\n").unwrap();
        let dep_edited =
            compile_program(check(&app)).ok().expect("dep-edited compile must succeed");
        assert_eq!(dep_edited.restored_module_count, 1, "an edited dep restores only core");
        assert_eq!(snapshot_count(&cache_dir), stored, "the dep's entry is replaced, not added");

        let input = lib.join("input.txt");
        let tracking =
            format!("let tracked: i32 = {{\n  k1/track-input(\"{}\")\n  1\n}}\n", input.display());
        fs::write(lib.join("tracked.k1"), tracking).unwrap();
        compile_program(check(&app)).ok().expect("tracking compile must succeed");
        fs::write(&input, "appeared").unwrap();
        let input_changed = compile_program(check(&app)).ok().expect("compile must succeed");
        assert_eq!(input_changed.restored_module_count, 1, "a changed input restores only core");

        let libs = "libs = [.{ name = \"z\", kind = :system }]";
        fs::write(
            lib.join("build.k1"),
            format!("fn module(): k1/module {{ .0 | .{{ {libs} }} }}\n"),
        )
        .unwrap();
        let libs_edited = compile_program(check(&app)).ok().expect("libs edit must succeed");
        assert_eq!(libs_edited.restored_module_count, 1, "an edited libs list restores only core");

        fs::write(lib.join("lib.k1"), "fn one(): i32 { 3 }\n").unwrap();
        let mut previous = dep_edited.plan.inputs_hashes().to_vec();
        for (restored, scenario) in [
            (1, "a dep edited since the previous check restores only core"),
            (1, "an edited dep was not stored"),
            (2, "a dep unchanged since the previous check was stored"),
        ] {
            let mut request = check(&app);
            request.lsp.previous_inputs_hashes = Some(previous);
            let k1 = compile_program(request).ok().expect("editor compile must succeed");
            assert_eq!(k1.restored_module_count, restored, "{scenario}");
            previous = k1.plan.inputs_hashes().to_vec();
        }

        let _ = fs::remove_dir_all(&dir);
    }

    #[test]
    fn crash_backtrace_is_symbolized() {
        if HOST_TARGET.platform() == Platform::PosixMacos && !Path::new("/usr/bin/atos").exists() {
            return;
        }
        set_home();
        let dir = std::env::temp_dir().join(format!("k1_backtrace_test_{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).unwrap();
        let app = dir.join("crasher.k1");
        fs::write(&app, "fn main() { crash(\"boom\") }\n").unwrap();
        let mut request = CompileRequest::new(app, Command::Build);
        request.tools.cache = false;
        let mut k1 = program_of(compile_program(request));
        let ctx = Context::create();
        codegen_module(&ctx, &mut k1).unwrap();
        let exe = kpath::join_pathbuf(&k1.ast.idents, k1.config.out_dir, "crasher");
        let output = std::process::Command::new(exe).output().unwrap();
        assert_eq!(output.status.signal(), Some(6));
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(stderr.contains("crasher/main"), "no symbolized frame in:\n{stderr}");
        let _ = fs::remove_dir_all(&dir);
    }

    #[test]
    fn trace_report_labels_generic_frames() {
        set_home();
        let dir = std::env::temp_dir().join(format!("k1_trace_test_{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).unwrap();
        let app = dir.join("traced.k1");
        let src = "fn inner[t](x: t): t { x }\nfn outer[t](x: t): t { inner(x) }\nfn main() { println(outer(3)) }\n";
        fs::write(&app, src).unwrap();
        let mut request = CompileRequest::new(app, Command::Check);
        request.tools.cache = false;
        request.tools.dump_trace = true;
        let k1 = program_of(compile_program(request));
        report_trace(&k1);
        let folded = kpath::join_pathbuf(&k1.ast.idents, k1.config.out_dir, "traced_trace.folded");
        assert!(fs::read_to_string(folded).unwrap().contains("outer[i64]"));
        let _ = fs::remove_dir_all(&dir);
    }

    #[test]
    fn plan_cache_follows_build_file() {
        set_home();
        let dir = std::env::temp_dir().join(format!("k1_plan_cache_test_{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        let app = dir.join("app");
        let lib = app.join("deps").join("lib");
        fs::create_dir_all(&lib).unwrap();
        fs::write(lib.join("lib.k1"), "fn one(): i32 { 1 }\n").unwrap();
        fs::write(app.join("main.k1"), "fn main(): i32 { 0 }\n").unwrap();
        let no_deps = "fn module(): k1/module { .0 }\n";
        fs::write(app.join("build.k1"), no_deps).unwrap();

        let cold = compile_program(check(&app)).ok().expect("cold compile must succeed");
        assert_eq!(cold.plan.modules().len(), 2, "core and app");
        let warm = compile_program(check(&app)).ok().expect("warm compile must succeed");
        assert_eq!(warm.plan.modules().len(), 2, "the cached plan is reused");

        fs::write(
            app.join("build.k1"),
            "fn module(): k1/module { .0 | .{ depend = [\"./deps/lib\"] } }\n",
        )
        .unwrap();
        let with_dep = compile_program(check(&app)).ok().expect("edited build.k1 must replan");
        assert_eq!(with_dep.plan.modules().len(), 3, "core, lib and app");

        fs::remove_dir_all(&lib).unwrap();
        let missing = compile_program(check(&app));
        assert!(missing.is_err(), "a removed dep dir invalidates the plan");

        let _ = fs::remove_dir_all(&dir);
    }

    #[test]
    fn disk_cache_restores_longest_valid_prefix() {
        set_home();
        let dir = std::env::temp_dir().join(format!("k1_disk_cache_test_{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).unwrap();
        let app = dir.join("app.k1");
        fs::write(&app, "fn main(): i32 { 0 }\n").unwrap();

        let cold = compile_program(check(&app)).ok().expect("cold compile must succeed");
        assert_eq!(cold.restored_module_count, 0, "first compile has nothing to restore");

        let warm = compile_program(check(&app)).ok().expect("warm compile must succeed");
        assert_eq!(warm.restored_module_count, 1, "unchanged input restores only core");

        fs::write(&app, "fn main(): i32 {\n  println(\"v2\")\n  0\n}\n").unwrap();
        let edited = compile_program(check(&app)).ok().expect("edited compile must succeed");
        assert_eq!(edited.restored_module_count, 1, "an edited app restores only core");

        let _ = fs::remove_dir_all(&dir);
    }
}

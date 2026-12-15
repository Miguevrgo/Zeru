//! The pipeline: load and parse every file, collect the items, type check
//! into the typed IR, build the MIR, lower that to LLVM, emit an object file
//! and link it statically, with no libc, through the system C compiler.

use inkwell::context::{AsContextRef, Context};
use inkwell::llvm_sys::LLVMDiagnosticSeverity;
use inkwell::llvm_sys::core::{
    LLVMContextSetDiagnosticHandler, LLVMDisposeMessage, LLVMGetDiagInfoDescription,
    LLVMGetDiagInfoSeverity,
};
use inkwell::llvm_sys::prelude::LLVMDiagnosticInfoRef;
use inkwell::passes::PassBuilderOptions;
use inkwell::targets::FileType;
use std::collections::HashMap;
use std::ffi::{CStr, c_void};
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::OnceLock;

use crate::ast::{Program, StatementKind};
use crate::check::Checker;
use crate::errors::{CompileError, Sources, Span, ZeruError, report_errors, tidy};
use crate::items::{Items, SourceModule};
use crate::lower::SafetyMode;
use crate::{lexer::Lexer, parser::Parser};

pub const RED: &str = "\x1b[1;38;2;224;108;117m";
pub const GREEN: &str = "\x1b[1;38;2;152;195;121m";
const YELLOW: &str = "\x1b[1;38;2;229;192;123m";
const VERB_WIDTH: usize = 9;

pub fn status(colour: &str, icon: char, verb: &str, detail: impl std::fmt::Display) {
    let (colour, reset) = crate::errors::paint(colour);
    eprintln!("  {colour}{icon} {verb:>VERB_WIDTH$}{reset} {detail}");
}

/// The standard library: `ZERU_STD_PATH`, or else the one beside the
/// compiler, so a compiler always reads the std it was released with.
pub(crate) fn std_path() -> Option<PathBuf> {
    static PATH: OnceLock<Option<PathBuf>> = OnceLock::new();
    PATH.get_or_init(|| {
        if let Some(path) = std::env::var_os("ZERU_STD_PATH") {
            return Some(path.into());
        }
        std_beside(&std::env::current_exe().ok()?)
    })
    .clone()
}

/// The `std` directory in the closest directory above `exe` that has one:
/// `~/.zeru/std` for `~/.zeru/bin/zeru`, and the repository's for
/// `target/release/zeru`.
fn std_beside(exe: &Path) -> Option<PathBuf> {
    exe.ancestors()
        .map(|dir| dir.join("std"))
        .find(|std| std.join("builtin.zr").is_file())
}

fn read(path: &Path) -> Result<String, CompileError> {
    std::fs::read_to_string(path).map_err(|error| CompileError::Read(path.to_path_buf(), error))
}

fn resolve_import(import: &str, root: &Path) -> Option<PathBuf> {
    let (base, relative) = match import.strip_prefix("std.") {
        Some(rest) => (std_path()?, rest),
        None => (root.to_path_buf(), import),
    };
    Some(base.join(relative.replace('.', "/")).with_extension("zr"))
}

/// Parse `source`, with what its `#test { }` holds when `tests`.
fn parse_file(
    path: &Path,
    source: &str,
    sources: &mut Sources,
    errors: &mut Vec<ZeruError>,
    tests: bool,
    std: bool,
) -> Program {
    let start = sources.push(path, source, std);
    let mut parser = Parser::new(Lexer::at(source, start));
    let mut program = parser.parse_program();
    errors.append(&mut parser.errors);
    if tests {
        if let Some(first) = program.tests.first() {
            sources.mark_tests(Span::new(first.span.start, sources.end()));
        }
        program.statements.append(&mut program.tests);
    }
    program
}

/// What checking a program gives: its typed IR and MIR, or its errors.
type Analysis = Result<(crate::tir::Program, Vec<crate::mir::Body>), Vec<ZeruError>>;

/// Everything before code generation: load and parse every file, collect the
/// items, type check, and build the MIR and check its borrows.
fn analyze(
    path: &Path,
    mode: SafetyMode,
    native: bool,
    tests: bool,
) -> Result<(Sources, Analysis), CompileError> {
    let user_code = read(path)?;
    let (sources, modules, errors) = load(path, &user_code, tests);
    if !errors.is_empty() {
        return Ok((sources, Err(errors)));
    }
    let items = Items::collect(&modules, &sources);
    let analysis = Checker::new(&items, &sources, crate::lower::simd_bytes(native))
        .check()
        .and_then(|mut program| {
            let bodies = crate::mir::build(&mut program, &sources, mode)?;
            let warnings = &mut program.warnings;
            warnings.retain(|warning| !sources.in_std(warning.span));
            tidy(warnings);
            Ok((program, bodies))
        });
    Ok((sources, analysis))
}

/// Check `path` (including `#test` blocks and without requiring `main`) without
/// generating code, reporting errors or warnings as text or JSON lines.
pub fn check(path: &Path, json: bool) -> Result<(), CompileError> {
    let (sources, analysis) = analyze(path, SafetyMode::Debug, false, true)?;
    let (errors, failed) = match analysis {
        Ok((program, _)) => (program.warnings, false),
        Err(errors) => (errors, true),
    };
    match json {
        true => errors
            .iter()
            .for_each(|error| println!("{}", error.json(&sources))),
        false => report_errors(&errors, &sources),
    }
    match failed {
        true => Err(CompileError::Unknown),
        false => Ok(()),
    }
}

/// Format each of `files` in place, or with `check` list those that are not
/// formatted, changing nothing. `-` formats stdin to stdout.
pub fn format(files: &[PathBuf], check: bool) -> Result<(), CompileError> {
    let mut failed = false;
    let mut unformatted = 0;
    for path in files {
        let stdin = path.as_os_str() == "-";
        let source = match stdin {
            true => std::io::read_to_string(std::io::stdin())?,
            false => read(path)?,
        };
        match crate::fmt::format(&source) {
            Ok(formatted) if stdin && !check => {
                let written =
                    std::io::Write::write_all(&mut std::io::stdout(), formatted.as_bytes());
                if let Err(error) = written
                    && error.kind() != std::io::ErrorKind::BrokenPipe
                {
                    return Err(error.into());
                }
            }
            Ok(formatted) if formatted == source => {}
            Ok(_) if check => {
                status(RED, '\u{ea6c}', "Unformatted", path.display());
                unformatted += 1;
            }
            Ok(formatted) => {
                std::fs::write(path, formatted)?;
                status(GREEN, '\u{eb6d}', "Formatted", path.display());
            }
            Err(errors) => {
                let mut sources = Sources::default();
                sources.push(path, &source, false);
                report_errors(&errors, &sources);
                failed = true;
            }
        }
    }
    match (failed, unformatted) {
        (true, _) => Err(CompileError::Unknown),
        (false, 0) => Ok(()),
        (false, count) => Err(CompileError::Unformatted(count)),
    }
}

/// Keep each error LLVM reports, as an asm instruction it does not know, in
/// the `Vec<String>` at `errors`: without this LLVM prints it and goes on.
extern "C" fn collect_error(info: LLVMDiagnosticInfoRef, errors: *mut c_void) {
    unsafe {
        if LLVMGetDiagInfoSeverity(info) != LLVMDiagnosticSeverity::LLVMDSError {
            return;
        }
        let text = LLVMGetDiagInfoDescription(info);
        let message = CStr::from_ptr(text).to_string_lossy().into_owned();
        LLVMDisposeMessage(text);
        (*errors.cast::<Vec<String>>()).push(message);
    }
}

/// Build `path` into `build/`, or with `tests` into a `-test` program that
/// runs the test its first argument numbers. Gives the program's path and
/// each test as its place and name.
pub fn compile(
    path: &Path,
    mode: SafetyMode,
    native: bool,
    keep_ir: bool,
    tests: bool,
) -> Result<(PathBuf, Vec<(String, String)>), CompileError> {
    if path.extension().is_none_or(|ext| ext != "zr") {
        status(YELLOW, '\u{ea6c}', "Warning", "Zeru extension is .zr");
    }
    let stem = path
        .file_stem()
        .and_then(|s| s.to_str())
        .ok_or(CompileError::InvalidPath)?;
    let name = &match tests {
        true => format!("{stem}-test"),
        false => stem.to_string(),
    };
    let build_dir = Path::new("build");
    let ir_path = build_dir.join(format!("{name}.ll"));
    let object_path = build_dir.join(format!("{name}.o"));
    let exe_path = build_dir.join(name);

    status(
        GREEN,
        '\u{eb6d}',
        "Compiling",
        format_args!("v{} ({})", env!("CARGO_PKG_VERSION"), path.display()),
    );
    let start = std::time::Instant::now();
    let (sources, analysis) = analyze(path, mode, native, tests)?;
    let (program, bodies) = analysis.map_err(|errors| {
        report_errors(&errors, &sources);
        CompileError::Unknown
    })?;
    report_errors(&program.warnings, &sources);
    let found = program
        .tests
        .iter()
        .map(|&test| {
            let function = &bodies[test.0 as usize];
            let (file, line, _) = sources.position(function.span).unwrap_or_default();
            let (_, name) = function.symbol.split_once('#').unwrap_or_default();
            (format!("{file}:L{line}"), name.to_string())
        })
        .collect();
    let mut rejected: Vec<String> = Vec::new();
    let context = Context::create();
    unsafe {
        LLVMContextSetDiagnosticHandler(
            (&context).as_ctx_ref(),
            Some(collect_error),
            (&raw mut rejected).cast(),
        );
    }
    let module = context.create_module(name);
    let machine = crate::lower::host_machine(mode, native);
    crate::lower::lower(
        &program, &bodies, &context, &module, &sources, mode, &machine,
    );
    module.verify()?;

    let options = PassBuilderOptions::create();
    options.set_loop_slp_vectorization(mode != SafetyMode::Debug);
    module.run_passes(mode.passes(), &machine, options)?;
    std::fs::create_dir_all(build_dir)?;
    let cleanup = || {
        let _ = std::fs::remove_file(&object_path);
        let _ = std::fs::remove_dir(build_dir);
    };
    if keep_ir {
        module.print_to_file(&ir_path)?;
    }
    if let Err(err) = machine.write_to_file(&module, FileType::Object, &object_path) {
        cleanup();
        return Err(err.into());
    }
    rejected.dedup();
    if !rejected.is_empty() {
        cleanup();
        return Err(CompileError::Rejected(rejected.join("\n")));
    }
    let link = Command::new("cc")
        .arg(&object_path)
        .arg("-o")
        .arg(&exe_path)
        .args(["-nostdlib", "-static", "-no-pie"])
        .status();
    let _ = std::fs::remove_file(&object_path);
    match link {
        Ok(status) if status.success() => {}
        Ok(status) => {
            cleanup();
            return Err(CompileError::Link(status));
        }
        Err(err) => {
            cleanup();
            return Err(err.into());
        }
    }

    let end = start.elapsed().as_secs_f64();
    status(
        GREEN,
        '\u{ef0a}',
        "Finished",
        format_args!("{mode} in {end:.3}s"),
    );
    if keep_ir {
        status(GREEN, '\u{eaf3}', "IR saved", ir_path.display());
    }
    Ok((exe_path, found))
}

/// Run each test of `path` whose name holds `filter`, in a process of its
/// own so a panic fails only that test: the passes as they finish, then the
/// failures with what they printed. Gives whether every test passed.
pub fn test(
    path: &Path,
    mode: SafetyMode,
    native: bool,
    filter: Option<&str>,
) -> Result<bool, CompileError> {
    let (exe_path, tests) = compile(path, mode, native, false, true)?;
    let ((green, reset), (red, _)) = (crate::errors::paint(GREEN), crate::errors::paint(RED));
    let start = std::time::Instant::now();
    let (mut passed, mut failed, mut filtered) = (0, Vec::new(), 0);
    for (index, (at, name)) in tests.iter().enumerate() {
        if filter.is_some_and(|filter| !name.contains(filter)) {
            filtered += 1;
            continue;
        }
        let (mut reader, writer) = std::io::pipe()?;
        let mut child = Command::new(&exe_path)
            .arg(index.to_string())
            .stdout(writer.try_clone()?)
            .stderr(writer)
            .spawn()?;
        let mut output = Vec::new();
        std::io::Read::read_to_end(&mut reader, &mut output)?;
        let output = String::from_utf8_lossy(&output).into_owned();
        match child.wait()? {
            done if done.success() => {
                println!("{green}[PASS]{reset} {at} {name}");
                passed += 1;
            }
            done => failed.push((at, name, output, done)),
        }
    }
    let end = start.elapsed().as_secs_f64();
    for (at, name, output, done) in &failed {
        println!("{red}[FAIL]{reset} {at} {name}");
        for line in output.lines() {
            println!("       {line}");
        }
        if output.trim().is_empty() {
            println!("       {done}");
        }
    }
    let filtered = match filtered {
        0 => String::new(),
        count => format!(", {count} filtered out"),
    };
    println!("{}", "-".repeat(27));
    println!(
        "{passed} passed, {} failed{filtered} in {end:.3}s",
        failed.len()
    );
    Ok(failed.is_empty())
}

/// Parse the prelude, the root file and every module they import, each into
/// a module of its own; with `tests`, the root needs no `main` and the files
/// outside std keep their tests.
fn load(path: &Path, user_code: &str, tests: bool) -> (Sources, Vec<SourceModule>, Vec<ZeruError>) {
    let mut sources = Sources::default();
    let mut errors = Vec::new();
    let builtin_disk = std::env::var_os("ZERU_STD_PATH")
        .and_then(|dir| std::fs::read_to_string(Path::new(&dir).join("builtin.zr")).ok());
    let prelude = parse_file(
        Path::new("std/builtin.zr"),
        builtin_disk
            .as_deref()
            .unwrap_or(include_str!("../std/builtin.zr")),
        &mut sources,
        &mut errors,
        false,
        true,
    );
    let root = parse_file(path, user_code, &mut sources, &mut errors, tests, false);
    let root_end = sources.end();
    if !tests
        && !root.statements.iter().any(
            |stmt| matches!(&stmt.kind, StatementKind::Function { name, .. } if name == "main"),
        )
    {
        let end = Span::new(root_end - 1, root_end);
        let mut error = ZeruError::syntax("Missing 'fn main'", end);
        error
            .help("a program starts at fn main(); add one")
            .fix(Span::new(end.start, end.start), "\nfn main() {\n}\n");
        errors.push(error);
    }
    let mut modules = vec![
        SourceModule {
            name: None,
            program: prelude,
            std: true,
            imports: HashMap::new(),
        },
        SourceModule {
            name: None,
            program: root,
            std: false,
            imports: HashMap::new(),
        },
    ];
    let dir = path.parent().unwrap_or(Path::new("."));
    let mut loaded: HashMap<PathBuf, usize> = HashMap::from([(path.to_path_buf(), 1)]);
    let mut next = 1;
    let mut std_missing = false;
    while next < modules.len() {
        let mut named: HashMap<String, (String, Span)> = HashMap::new();
        for (import, span) in imports(&modules[next].program) {
            let short = import.rsplit('.').next().unwrap_or_default().to_string();
            match named.get(&short) {
                Some((full, _)) if *full == import => continue,
                Some((full, first)) => {
                    let mut error = ZeruError::semantic(
                        format!(
                            "'{import}' and '{full}' are both called '{short}'; a file can import only one of them"
                        ),
                        span,
                    );
                    error.note(format!("'{full}' is imported here"), *first);
                    errors.push(error);
                    continue;
                }
                None => {}
            }
            named.insert(short, (import.clone(), span));
            let Some(file) = resolve_import(&import, dir) else {
                if !std_missing {
                    errors.push(ZeruError::semantic(
                        "The standard library is not beside the compiler; set ZERU_STD_PATH",
                        span,
                    ));
                }
                std_missing = true;
                continue;
            };
            if let Some(&module) = loaded.get(&file) {
                modules[next].imports.insert(import, module);
                continue;
            }
            let Ok(source) = std::fs::read_to_string(&file) else {
                let mut error = ZeruError::semantic(
                    format!("Module '{import}' not found at {}", file.display()),
                    span,
                );
                let known: Vec<String> = match import.starts_with("std.") {
                    true => crate::check::suggest::std_modules()
                        .iter()
                        .map(|m| m.0.clone())
                        .collect(),
                    false => local_modules(dir),
                };
                let at = sources.word_in(span, &import);
                crate::check::suggest::did_you_mean(&mut error, &import, &known, at);
                errors.push(error);
                continue;
            };
            let program = parse_file(
                &file,
                &source,
                &mut sources,
                &mut errors,
                tests && !import.starts_with("std."),
                import.starts_with("std."),
            );
            let module = modules.len();
            loaded.insert(file, module);
            modules.push(SourceModule {
                name: Some(import.clone()),
                program,
                std: import.starts_with("std."),
                imports: HashMap::new(),
            });
            modules[next].imports.insert(import, module);
        }
        next += 1;
    }
    (sources, modules, errors)
}

/// The modules beside the root file, as an import names them.
fn local_modules(dir: &Path) -> Vec<String> {
    let dir = if dir.as_os_str().is_empty() {
        Path::new(".")
    } else {
        dir
    };
    let files = std::fs::read_dir(dir).into_iter().flatten().flatten();
    files
        .filter_map(|entry| {
            let path = entry.path();
            (path.extension()? == "zr").then(|| path.file_stem()?.to_str().map(String::from))?
        })
        .collect()
}

fn imports(program: &Program) -> Vec<(String, Span)> {
    program
        .statements
        .iter()
        .filter_map(|statement| match &statement.kind {
            StatementKind::Import { path, .. } => Some((path.join("."), statement.span)),
            _ => None,
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use std::path::{Path, PathBuf};

    #[test]
    fn std_is_found_above_the_compiler() {
        let exe = std::env::current_exe().unwrap();
        let repo = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
        assert_eq!(super::std_beside(&exe), Some(repo.join("std")));
    }

    #[test]
    fn std_modules_check() {
        let repo = PathBuf::from(env!("CARGO_MANIFEST_DIR"));
        let std_dir = repo.join("std");
        let mut imports = String::new();
        fn collect(base: &std::path::Path, dir: &std::path::Path, out: &mut String) {
            for entry in std::fs::read_dir(dir).unwrap().map(Result::unwrap) {
                let path = entry.path();
                if path.is_dir() {
                    collect(base, &path, out);
                } else if path.extension().and_then(|e| e.to_str()) == Some("zr") {
                    let rel = path.strip_prefix(base).unwrap().with_extension("");
                    let name = rel.to_str().unwrap().replace('/', ".");
                    if name != "builtin" {
                        out.push_str(&format!("import std.{name};\n"));
                    }
                }
            }
        }
        collect(&std_dir, &std_dir, &mut imports);
        imports.push_str("fn main() {}\n");
        let (sources, modules, errors) = super::load(Path::new("std_check.zr"), &imports, false);
        assert!(errors.is_empty(), "{errors:?}");
        let items = super::Items::collect(&modules, &sources);
        let mut program = super::Checker::new(&items, &sources, 16)
            .check_all_std()
            .expect("all stdlib modules check cleanly");
        let bodies = crate::mir::build(&mut program, &sources, super::SafetyMode::Debug)
            .expect("std MIR builds");
        assert!(!bodies.is_empty());
    }
}

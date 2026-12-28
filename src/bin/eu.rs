extern crate eucalypt;

use std::process;
use std::thread;

use std::io::{IsTerminal, Write};

use eucalypt::common::depth::stack_size;
use eucalypt::common::diagnostic_json::JsonLevel;
use eucalypt::driver::check;
use eucalypt::driver::doc;
use eucalypt::driver::error::EucalyptError;
use eucalypt::driver::error_codes;
use eucalypt::driver::format;
use eucalypt::driver::lsp;
use eucalypt::driver::options::{ErrorFormat, EucalyptOptions};
use eucalypt::driver::prepare::{self, Command};
use eucalypt::driver::source::SourceLoader;
use eucalypt::driver::tester;
use eucalypt::driver::{eval, statistics::Statistics};
use eucalypt::eprintln;

pub fn main() {
    eucalypt::eval::machine::crash::install_crash_handler();

    ctrlc::set_handler(|| {
        eucalypt::eval::machine::interrupt::set_interrupted();
    })
    .expect("failed to set Ctrl-C handler");

    // The OS default stack (8 MiB on macOS, 2–8 MiB on Linux) is too small
    // for deeply nested expressions, and for the in-process test runner,
    // which accumulates stack depth across 100+ tests.
    let exit_code = thread::Builder::new()
        .stack_size(stack_size("EU_TEST_STACK_KIB"))
        .spawn(run)
        .expect("failed to spawn main thread")
        .join()
        .expect("main thread panicked");
    // DIAGNOSTIC ONLY (bead eu-qm7f): no-op unless EU_ENV_DEPTH_HISTOGRAM=1.
    eucalypt::eval::machine::env::env_depth_diag::dump();
    // DIAGNOSTIC ONLY (bead eu-ttpl): no-op unless EU_ENV_LAYOUT_HISTOGRAM=1.
    eucalypt::eval::machine::env::env_layout_diag::dump();
    process::exit(exit_code);
}

fn run() -> i32 {
    let _stack_guard = eucalypt::eval::machine::crash::record_stack_guard();

    let opt = EucalyptOptions::from_args();

    // LSP mode runs the language server and exits
    if opt.lsp() {
        match lsp::run() {
            Ok(code) => return code,
            Err(e) => {
                eprintln!("LSP server error: {e}");
                return 2;
            }
        }
    }

    // Past the LSP branch, this process is the plain CLI: evaluation runs on
    // this thread, and the only others are the original thread parked in
    // `join` and the Ctrl-C watcher parked in a signal wait — neither holds a
    // lock a forked child could deadlock on. Vouch for it, so process
    // parallelism (`par-map` and friends) may fork workers here. Nothing else
    // — the LSP server, the WASM API, embedders, the test harness — does, and
    // there `par-*` is simply sequential.
    #[cfg(unix)]
    eucalypt::eval::stg::parallel::fork::declare_fork_safe_host();

    // For a dry run, just explain the options
    if opt.explain() {
        return match writeln!(std::io::stdout(), "{}", opt.explanation()) {
            Err(e) => failure_exit_code(e.into()),
            Ok(()) => 0,
        };
    }

    // `eu error <CODE>`: look up a stable error code in the catalogue and exit
    if opt.error_code().is_some() {
        match error_codes::run(&opt) {
            Ok(exit) => return exit,
            Err(e) => {
                eprintln!("{e}");
                return 2;
            }
        }
    }

    // Test mode is substantially different, delegate everything to
    // the tester
    if opt.test() {
        match tester::test(&opt) {
            Ok(exit) => return exit,
            Err(e) => return report_failure(e),
        }
    }

    // Format mode handles its own input loading
    if opt.format() {
        match format::format(&opt) {
            Ok(exit) => return exit,
            Err(e) => {
                eprintln!("{e}");
                return 2;
            }
        }
    }

    // Check mode: validate type annotations then exit
    if opt.check() {
        match check::check(&opt) {
            Ok(exit) => return exit,
            Err(e) => {
                eprintln!("{e}");
                return 2;
            }
        }
    }

    // Doc mode: extract and render documentation then exit
    if opt.doc_mode() {
        match doc::doc(&opt) {
            Ok(exit) => return exit,
            Err(e) => return failure_exit_code(e),
        }
    }

    // No files, no -e, and stdin is a terminal — show help.
    if opt.explicit_inputs.is_empty() && opt.evaluate.is_none() && std::io::stdin().is_terminal() {
        use clap::CommandFactory;
        let printed = eucalypt::driver::options::EucalyptCli::command()
            .print_help()
            .and_then(|()| writeln!(std::io::stdout()));
        return match printed {
            Err(e) => failure_exit_code(e.into()),
            Ok(()) => 0,
        };
    }

    // Anything else is going to involve reading the inputs
    let mut loader = SourceLoader::new(opt.lib_path().to_vec())
        .with_args(opt.args().to_vec())
        .with_seed(opt.seed())
        // Inspection-only invocations (`eu dump <phase>`) embed the compiled
        // unit — including the `__io` pseudoblock — into their output.  Build
        // a sanitised `__io` (empty env) so the real process environment, and
        // any secrets held in env vars, are never printed.  Eval/run keeps the
        // real environment.
        .with_deterministic_io(opt.inspects_ir())
        .with_json_diagnostics(*opt.error_format() == ErrorFormat::Json);

    // Load the pre-compiled prelude blob once and store it in the loader.
    // cook() will seed the Distributor with blob.operators; after prepare(),
    // eval::run() extracts the blob and passes it to the Executor for runtime
    // loading — no second deserialisation.
    #[cfg(not(target_arch = "wasm32"))]
    if let Some(blob) = eucalypt::driver::eval::maybe_load_prelude_blob(&opt) {
        if let Err(e) = loader.set_prelude_blob(blob) {
            let diag = e.to_diagnostic(loader.source_map());
            loader.diagnose_to_stderr(&diag);
            return exit_code(&opt, 1, &Statistics::default());
        }
    }

    // Load and translate to core, handling errors by printing
    // diagnostic
    let mut statistics = Statistics::default();
    match prepare::prepare(&opt, &mut loader, statistics.timings_mut()) {
        Err(e) if e.is_broken_pipe() => return exit_code(&opt, 0, &statistics),
        Err(e) => {
            let diag = e.to_diagnostic_with_source(loader.source_map(), loader.files());
            loader.diagnose_to_stderr(&diag);
            return exit_code(&opt, 1, &statistics);
        }
        Ok(Command::Exit) => return exit_code(&opt, 0, &statistics),
        Ok(Command::Continue) => {}
    }

    // Run the bidirectional type checker and emit warnings — the same check
    // `eu check` runs. Which checker the eval path uses (blob-core or
    // source) is decided in `check::eval_path_type_check`, shared with the
    // in-process test runner so the harness exercises the same dispatch
    // (eu-8ke8a; see eu-rb5n for the blob-core path).
    let type_findings = {
        let mut writer = codespan_reporting::term::termcolor::StandardStream::stderr(
            codespan_reporting::term::termcolor::ColorChoice::Auto,
        );
        let verdict = check::eval_path_type_check(&opt, &loader, &mut writer);
        match verdict {
            check::EvalPathCheck::Proceed(findings) => findings,
            check::EvalPathCheck::StrictFailure => return exit_code(&opt, 1, &statistics),
        }
    };

    // Resolve type aliases inside TypeData primitives using the pre-pruning
    // aliases (which include definitions removed by DCE).
    {
        let core_expr = loader.core().expr.clone();
        let resolved = loader.resolved_typedata();
        if !resolved.is_empty() {
            match eucalypt::core::typecheck::resolve_typedata::resolve_typedata_aliases(
                &core_expr, resolved,
            ) {
                Ok(resolved) => loader.set_core_expr(resolved),
                Err(e) => {
                    let diag = EucalyptError::from(e)
                        .to_diagnostic_with_source(loader.source_map(), loader.files());
                    loader.diagnose_to_stderr(&diag);
                    return exit_code(&opt, 1, &statistics);
                }
            }
        }
    }

    if opt.run() || opt.dump_stg() || opt.dump_runtime() || opt.dump_reflatten() {
        // run manages error reporting
        match eval::run_with_type_findings(&opt, loader, type_findings) {
            Ok(result) => {
                statistics.merge(result.stats);
                let code = result.exit_code.map_or(0, |c| c as i32);
                return exit_code(&opt, code, &statistics);
            }
            _ => return exit_code(&opt, 1, &statistics),
        }
    }

    exit_code(&opt, 0, &statistics)
}

/// Report a driver error on stderr and return exit code 2.
///
/// A closed stdout pipe (`eu doc … | head`, `eu --explain | head`) is not a
/// failure — the reader has what it wanted — so it exits 0 silently, as
/// rendering already does for a broken pipe (eu-1tkk.7.25).
///
/// `eu test` does not come here: its exit code is the suite's verdict, so it
/// absorbs a closed pipe itself and still runs every test, and any error it
/// does return goes to [`report_failure`].
fn failure_exit_code(e: EucalyptError) -> i32 {
    if e.is_broken_pipe() {
        0
    } else {
        report_failure(e)
    }
}

/// Report a driver error on stderr and return exit code 2, whatever it is.
///
/// For a command whose exit code is a verdict (`eu test`), no error may
/// become a silent success, a broken pipe included.
fn report_failure(e: EucalyptError) -> i32 {
    eprintln!("{e}");
    2
}

/// Optionally dump stats to stderr and/or write JSON file, then return exit code.
///
/// A statistics file the user asked for that cannot be written is an error:
/// it is reported on stderr naming the path, and a run that would otherwise
/// succeed exits 2, the driver-error code. A run that is already failing
/// keeps its own exit code, so the original verdict is not masked
/// (eu-oaz72.208).
pub fn exit_code(opts: &EucalyptOptions, code: i32, stats: &Statistics) -> i32 {
    if opts.statistics() {
        eprintln!();
        eprintln!("══════════════════════════════════════════════════════");
        eprintln!("STATISTICS");
        eprintln!("══════════════════════════════════════════════════════");
        eprintln!();
        eprintln!("{stats}");
    }

    if let Some(path) = opts.statistics_file() {
        let json = serde_json::to_string_pretty(&stats.to_json()).unwrap_or_default();
        if let Err(e) = std::fs::write(path, json) {
            eprintln!(
                "{}",
                opts.error_format().unlocated_line(
                    JsonLevel::Error,
                    &format!("could not write statistics file {}: {e}", path.display())
                )
            );
            if code == 0 {
                return 2;
            }
        }
    }

    code
}

/// Optionally dump stats to stderr and/or write JSON file, then exit.
pub fn exit(opts: &EucalyptOptions, code: i32, stats: &Statistics) {
    process::exit(exit_code(opts, code, stats))
}

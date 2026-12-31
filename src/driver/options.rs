//! Command line argument handling with clap v4 and subcommands.

use crate::{
    common::diagnostic_json::{JsonDiagnostic, JsonLevel},
    eval::stg::RenderType,
    syntax::input::{Input, Locator},
};
use crate::{driver::error::EucalyptError, eval::stg::StgSettings};
use clap::{Args, CommandFactory, Parser, Subcommand};
use std::ffi::OsString;
use std::io::IsTerminal;
use std::path::PathBuf;
use std::str::FromStr;

/// Default number of rows in the `--profile` table (eu-oaz72.37).
pub const DEFAULT_PROFILE_TOP: usize = 30;

/// Format for error output
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub enum ErrorFormat {
    /// Human-readable codespan diagnostic output (default)
    #[default]
    Human,
    /// Structured JSON output for tooling integration
    Json,
}

impl ErrorFormat {
    /// The line that reports a diagnostic with no source position, such as
    /// a file that could not be written.
    pub fn unlocated_line(&self, level: JsonLevel, message: &str) -> String {
        self.unlocated_with_help(level, message, &[])
    }

    /// As [`unlocated_line`](Self::unlocated_line), with hints: a `help:`
    /// line for each in the human form, the `notes` in the JSON one.
    fn unlocated_with_help(&self, level: JsonLevel, message: &str, help: &[&str]) -> String {
        let hints = help.iter().map(|h| format!("help: {h}"));
        match self {
            ErrorFormat::Human => {
                let level = match level {
                    JsonLevel::Error => "error",
                    JsonLevel::Warning => "warning",
                };
                hints.fold(format!("{level}: {message}"), |text, hint| {
                    format!("{text}\n  {hint}")
                })
            }
            ErrorFormat::Json => JsonDiagnostic {
                notes: hints.collect(),
                ..JsonDiagnostic::unlocated(level, message)
            }
            .to_line(),
        }
    }
}

impl std::str::FromStr for ErrorFormat {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        match s {
            "human" => Ok(ErrorFormat::Human),
            "json" => Ok(ErrorFormat::Json),
            _ => Err(format!(
                "unknown error format '{}' (expected 'human' or 'json')",
                s
            )),
        }
    }
}

impl std::fmt::Display for ErrorFormat {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ErrorFormat::Human => write!(f, "human"),
            ErrorFormat::Json => write!(f, "json"),
        }
    }
}

/// Output format for `eu doc`.
#[derive(clap::ValueEnum, Debug, Clone, PartialEq, Eq, Default)]
pub enum DocFormat {
    /// Markdown documentation (default)
    #[default]
    #[value(name = "md")]
    Markdown,
    /// JSON Schema output
    #[value(name = "json")]
    Json,
}

/// Flags shared between `run` and `test` subcommands.
#[derive(Args, Debug, Clone)]
pub struct CommonArgs {
    /// Add directory to lib path
    #[arg(short = 'L', long = "lib-path", action = clap::ArgAction::Append)]
    pub lib_path: Vec<PathBuf>,

    /// Don't load the standard prelude
    #[arg(short = 'Q', long = "no-prelude")]
    pub no_prelude: bool,

    /// Turn on debug features
    #[arg(short = 'd', long = "debug")]
    pub debug: bool,

    /// Run the type checker before evaluation, reporting warnings to stderr
    /// (no-op since 0.11.0 — type checking always runs; kept for backwards compatibility)
    #[arg(long = "type-check")]
    pub type_check: bool,

    /// Limit managed heap to SIZE MiB (default: 32768, i.e. 32 GiB; use 0 for unbounded)
    #[arg(long = "heap-limit-mib", default_value = "32768")]
    pub heap_limit_mib: usize,
}

impl CommonArgs {
    /// Convert `heap_limit_mib` (0 = unbounded) to `Option<usize>`.
    fn heap_limit(&self) -> Option<usize> {
        match self.heap_limit_mib {
            0 => None,
            n => Some(n),
        }
    }
}

/// Eucalypt - A functional language for structured data
#[derive(Parser, Debug, Clone)]
#[command(name = "eu")]
#[command(about = "A functional language for structured data")]
#[command(version)]
pub struct EucalyptCli {
    /// Force source-prelude pipeline even when pre-compiled blob is available
    #[arg(long = "source-prelude", global = true)]
    pub source_prelude: bool,

    #[command(subcommand)]
    pub command: Option<Commands>,

    /// Files to process (used when no subcommand specified)
    #[arg(value_name = "FILES")]
    pub files: Vec<String>,
}

#[derive(Subcommand, Debug, Clone)]
pub enum Commands {
    /// Evaluate eucalypt code (default)
    Run(RunArgs),
    /// Run tests
    Test(TestArgs),
    /// Dump intermediate representations
    Dump(DumpArgs),
    /// Show version information
    Version,
    /// Explain what would be executed
    Explain(ExplainArgs),
    /// List targets defined in the source
    ListTargets(ListTargetsArgs),
    /// Format eucalypt source files
    Fmt(FmtArgs),
    /// Start the Language Server Protocol server
    Lsp,
    /// Check type annotations in eucalypt source files
    Check(CheckArgs),
    /// Extract documentation from eucalypt source files
    Doc(DocCliArgs),
    /// Look up a stable error code in the catalogue (see docs/reference/error-codes.md)
    Error(ErrorArgs),
}

#[derive(Args, Debug, Clone)]
pub struct ErrorArgs {
    /// Stable error code to look up, e.g. EU-EVAL-TYPE
    #[arg(value_name = "CODE")]
    pub code: String,
}

#[derive(Args, Debug, Clone)]
pub struct CheckArgs {
    /// Add directory to lib path
    #[arg(short = 'L', long = "lib-path", action = clap::ArgAction::Append)]
    pub lib_path: Vec<PathBuf>,

    /// Treat type annotation warnings as errors
    #[arg(long = "strict")]
    pub strict: bool,

    /// Files to type-check
    #[arg(value_name = "FILES")]
    pub files: Vec<String>,
}

#[derive(Args, Debug, Clone)]
pub struct DocCliArgs {
    /// Output format: md (Markdown, default) or json (JSON Schema)
    #[arg(long = "format", value_enum, default_value = "md")]
    pub format: DocFormat,

    /// Generate documentation for the embedded prelude
    #[arg(long = "prelude")]
    pub prelude: bool,

    /// Report documentation coverage, and fail if a doc string disagrees with
    /// its definition; with --output-dir, fail if the pages there are stale
    #[arg(long = "check")]
    pub check_coverage: bool,

    /// Directory for the pages of the prelude reference and names.json, a
    /// list of its names (implies --prelude)
    #[arg(long = "output-dir", value_name = "DIR", conflicts_with = "files")]
    pub output_dir: Option<PathBuf>,

    /// Files to document
    #[arg(value_name = "FILES", conflicts_with = "prelude")]
    pub files: Vec<String>,
}

#[derive(Args, Debug, Clone)]
pub struct RunArgs {
    #[command(flatten)]
    pub common: CommonArgs,

    /// Target to run (identified by target metadata in eucalypt source)
    #[arg(short = 't', long = "target", conflicts_with = "evaluate")]
    pub target: Option<String>,

    /// Expression to evaluate
    #[arg(short = 'e', long = "eval")]
    pub evaluate: Option<String>,

    /// Output file to export to
    #[arg(short = 'o', long = "output")]
    pub output: Option<PathBuf>,

    /// Format to export output in (e.g. yaml, json, toml, text)
    #[arg(short = 'x', long = "export")]
    pub export_type: Option<String>,

    /// Shortcut for `-x json`
    #[arg(short = 'j', long = "json")]
    pub json: bool,

    /// Collect inputs as named collection
    #[arg(short = 'c', long = "collect-as")]
    pub collect_as: Option<String>,

    /// Name inputs in collection
    #[arg(short = 'N', long = "name-inputs")]
    pub name_inputs: bool,

    /// Show no type warnings (with --strict, any still stops the run)
    #[arg(long = "suppress-type-warnings")]
    pub suppress_type_warnings: bool,

    /// Treat type warnings as errors and abort before evaluation
    #[arg(long = "strict")]
    pub strict: bool,

    /// Disable dead code elimination (for debugging)
    #[arg(long = "no-dce")]
    pub no_dce: bool,

    /// Suppress demand analysis pass (all demands remain at Unknown)
    #[arg(long = "suppress-demand-analysis")]
    pub suppress_demand_analysis: bool,

    // `-S` and `--statistics-file` are `eu run` flags only: they report the
    // statistics of one evaluation, and every other subcommand rejects them
    // rather than accept them and report nothing (eu-85smg).
    /// Print metrics to stderr before exiting
    #[arg(short = 'S', long = "statistics")]
    pub statistics: bool,

    /// Write statistics as JSON to a file
    #[arg(long = "statistics-file")]
    pub statistics_file: Option<PathBuf>,

    /// Seed for random number generation (for reproducible results)
    #[arg(long = "seed")]
    pub seed: Option<i64>,

    /// Error output format: 'human' (default) or 'json'
    #[arg(long = "error-format", default_value = "human")]
    pub error_format: ErrorFormat,

    /// Show the raw, uncurated continuation-stack trace on execution errors
    /// (the default trace is curated: library plumbing dropped, recursion
    /// collapsed, length budgeted)
    #[arg(long = "debug-trace")]
    pub debug_trace: bool,

    /// Profile the run: attribute ticks, allocations and bytes to source
    /// functions and print the top entries to stderr
    #[arg(long = "profile")]
    pub profile: bool,

    /// Number of entries in the --profile table
    #[arg(long = "profile-top", value_name = "N", default_value_t = DEFAULT_PROFILE_TOP)]
    pub profile_top: usize,

    /// Write sampled folded stacks (flame-graph input) to FILE; implies
    /// --profile
    #[arg(long = "profile-folded", value_name = "FILE")]
    pub profile_folded: Option<PathBuf>,

    /// Allow IO monad operations (shell execution)
    #[arg(short = 'I', long = "allow-io")]
    pub allow_io: bool,

    /// Files to process
    #[arg(value_name = "FILES")]
    pub files: Vec<String>,

    /// Arguments to pass to the eucalypt program (after --)
    #[arg(last = true, value_name = "ARGS")]
    pub args: Vec<String>,
}

#[derive(Args, Debug, Clone)]
pub struct TestArgs {
    #[command(flatten)]
    pub common: CommonArgs,

    /// Target to test (identified by target metadata in eucalypt source)
    #[arg(short = 't', long = "target")]
    pub target: Option<String>,

    /// Output file for test report
    #[arg(short = 'o', long = "output")]
    pub output: Option<PathBuf>,

    /// Open a browser window on the test report if appropriate
    #[arg(long = "open")]
    pub open_browser: bool,

    /// Allow IO monad operations (shell execution) in tests
    #[arg(short = 'I', long = "allow-io")]
    pub allow_io: bool,

    /// Files to test
    #[arg(value_name = "FILES")]
    pub files: Vec<String>,
}

#[derive(Args, Debug, Clone)]
pub struct DumpArgs {
    /// Phase to dump
    #[arg(value_enum)]
    pub phase: DumpPhase,

    /// Target to dump (identified by target metadata in eucalypt source)
    #[arg(short = 't', long = "target")]
    pub target: Option<String>,

    /// Write core expressions as eucalypt that `parse-embed: :CORE` reads
    #[arg(long = "embed")]
    pub quote_embed: bool,

    /// When outputting AST or Core expressions, quote as debug print of structure
    #[arg(long = "debug-format")]
    pub quote_debug: bool,

    /// Files to dump
    #[arg(value_name = "FILES")]
    pub files: Vec<String>,
}

#[derive(clap::ValueEnum, Debug, Clone)]
pub enum DumpPhase {
    /// Parse and dump syntax tree
    Ast,
    /// Dump core expression as initially translated from syntax tree
    Desugared,
    /// Dump core expression once operator soup has been analysed for precedence
    Cooked,
    /// Dump core expression after SCC-based LetRec splitting
    Split,
    /// Dump core expression once inliner pass has run
    Inlined,
    /// Dump core expression once dead code has been eliminated
    Pruned,
    /// Dump core expression with demand annotations
    Demands,
    /// Dump core expression after re-flattening nested Let scopes
    Reflatten,
    /// Dump compiled STG syntax
    Stg,
    /// Dump code for runtime globals
    Runtime,
}

#[derive(Args, Debug, Clone)]
pub struct ExplainArgs {
    /// Files (when explaining default run behavior)
    #[arg(value_name = "FILES")]
    pub files: Vec<String>,
}

#[derive(Args, Debug, Clone)]
pub struct ListTargetsArgs {
    /// Files to analyze for targets
    #[arg(value_name = "FILES")]
    pub files: Vec<String>,
}

#[derive(Args, Debug, Clone)]
pub struct FmtArgs {
    /// Files to format
    #[arg(value_name = "FILES")]
    pub files: Vec<String>,

    /// Line width for formatting (default: 80)
    #[arg(short = 'w', long = "width", default_value = "80")]
    pub width: usize,

    /// Modify files in place
    #[arg(long = "write")]
    pub write: bool,

    /// Check if files are formatted (exit 1 if not)
    #[arg(long = "check")]
    pub check: bool,

    /// Full reformatting mode (instead of conservative)
    #[arg(long = "reformat")]
    pub reformat: bool,

    /// Indent size in spaces (default: 2)
    #[arg(long = "indent", default_value = "2")]
    pub indent: usize,
}

/// Combined options structure that maintains compatibility
#[derive(Debug, Clone, Default)]
pub struct EucalyptOptions {
    // Global options
    pub lib_path: Vec<PathBuf>,
    pub no_prelude: bool,
    pub debug: bool,
    pub statistics: bool,
    pub statistics_file: Option<PathBuf>,

    // Command-specific options (flattened from subcommands)
    pub target: Option<String>,
    pub output: Option<PathBuf>,
    pub evaluate: Option<String>,
    pub export_type: Option<String>,
    pub json: bool,
    pub collect_as: Option<String>,
    pub name_inputs: bool,
    pub quote_embed: bool,
    pub quote_debug: bool,
    pub open_browser: bool,

    // Command type flags (for backward compatibility)
    pub explain: bool,
    pub version: bool,
    pub list_targets: bool,
    pub test: bool,
    /// When true, `prepare()` returns after desugaring without running
    /// cook/eliminate/inline.  Set during test *plan analysis* (discovering
    /// targets) and cleared for test *execution* (running each target).
    pub plan_only: bool,
    pub parse: bool,
    pub dump_desugared: bool,
    pub dump_cooked: bool,
    pub dump_split: bool,
    pub dump_inlined: bool,
    pub dump_pruned: bool,
    pub dump_demands: bool,
    pub dump_reflatten: bool,
    pub dump_stg: bool,
    pub dump_runtime: bool,

    // LSP mode
    pub lsp: bool,

    // Check mode
    pub check: bool,
    pub check_strict: bool,

    // Doc mode
    pub doc_mode: bool,
    pub doc_prelude: bool,
    pub doc_format: DocFormat,
    pub doc_coverage_check: bool,
    pub doc_output_dir: Option<PathBuf>,

    // Type check before evaluation
    // (always runs since 0.11.0; this field is kept for backwards compatibility)
    pub type_check: bool,

    // Suppress type-checking warnings (checker still runs)
    pub suppress_type_warnings: bool,

    // Format command options
    pub format: bool,
    pub format_width: usize,
    pub format_write: bool,
    pub format_check: bool,
    pub format_reformat: bool,
    pub format_indent: usize,

    // Optimisation flags
    pub no_dce: bool,

    // Prelude path control
    /// Force the source-prelude pipeline even when a pre-compiled blob is
    /// available.  Equivalent to setting `EU_SOURCE_PRELUDE=1`.
    pub source_prelude: bool,

    // Error format
    pub error_format: ErrorFormat,

    // Show the raw, uncurated continuation-stack trace on execution errors
    pub debug_trace: bool,

    // Source-level profiling (eu-oaz72.37)
    pub profile: bool,
    pub profile_top: usize,
    pub profile_folded: Option<PathBuf>,

    // STG settings (flattened)
    pub stg_settings: StgSettings,

    // Input handling
    pub explicit_inputs: Vec<Input>,
    pub prologue_inputs: Vec<Input>,
    pub epilogue_inputs: Vec<Input>,

    // Command-line arguments passed after -- separator
    pub args: Vec<String>,

    // Seed for random number generation
    pub seed: Option<i64>,

    // IO monad permission flag
    pub allow_io: bool,

    // `eu error <CODE>` — the code to look up in the catalogue
    pub error_code: Option<String>,
}

/// Extract `CommonArgs` from whatever subcommand is active, falling
/// back to defaults for subcommands that don't carry them.
fn common_args(command: &Option<Commands>) -> CommonArgs {
    match command {
        Some(Commands::Run(args)) => args.common.clone(),
        Some(Commands::Test(args)) => args.common.clone(),
        other => CommonArgs {
            lib_path: match other {
                Some(Commands::Check(args)) => args.lib_path.clone(),
                _ => vec![],
            },
            no_prelude: false,
            debug: false,
            type_check: false,
            heap_limit_mib: 32768,
        },
    }
}

impl From<EucalyptCli> for EucalyptOptions {
    fn from(cli: EucalyptCli) -> Self {
        // Extract common args once
        let common = common_args(&cli.command);

        // Convert files to inputs
        let mut explicit_inputs = Vec::new();
        let files = match &cli.command {
            Some(Commands::Run(args)) => &args.files,
            Some(Commands::Test(args)) => &args.files,
            Some(Commands::Dump(args)) => &args.files,
            Some(Commands::Explain(args)) => &args.files,
            Some(Commands::ListTargets(args)) => &args.files,
            Some(Commands::Fmt(args)) => &args.files,
            Some(Commands::Version) | Some(Commands::Lsp) => &cli.files,
            Some(Commands::Check(args)) => &args.files,
            Some(Commands::Doc(args)) => &args.files,
            Some(Commands::Error(_)) => &cli.files,
            None => &cli.files,
        };

        for file in files {
            if let Ok(input) = Input::from_str(file) {
                explicit_inputs.push(input);
            }
        }

        // Extract command-specific options
        let (
            target,
            output,
            evaluate,
            export_type,
            json,
            collect_as,
            name_inputs,
            quote_embed,
            quote_debug,
            open_browser,
        ) = match &cli.command {
            Some(Commands::Run(args)) => (
                args.target.clone(),
                args.output.clone(),
                args.evaluate.clone(),
                args.export_type.clone(),
                args.json,
                args.collect_as.clone(),
                args.name_inputs,
                false,
                false,
                false,
            ),
            Some(Commands::Test(args)) => (
                args.target.clone(),
                args.output.clone(),
                None,
                None,
                false,
                None,
                false,
                false,
                false,
                args.open_browser,
            ),
            Some(Commands::Dump(args)) => (
                args.target.clone(),
                None,
                None,
                None,
                false,
                None,
                false,
                args.quote_embed,
                args.quote_debug,
                false,
            ),
            _ => (
                None, None, None, None, false, None, false, false, false, false,
            ),
        };

        // Set command type flags for backward compatibility
        let (
            explain,
            version,
            test,
            parse,
            dump_desugared,
            dump_cooked,
            dump_split,
            dump_inlined,
            dump_pruned,
            dump_demands,
            dump_reflatten,
            dump_stg,
            dump_runtime,
            list_targets,
        ) = match &cli.command {
            Some(Commands::Version) => (
                false, true, false, false, false, false, false, false, false, false, false, false,
                false, false,
            ),
            Some(Commands::Explain(_)) => (
                true, false, false, false, false, false, false, false, false, false, false, false,
                false, false,
            ),
            Some(Commands::Test(_)) => (
                false, false, true, false, false, false, false, false, false, false, false, false,
                false, false,
            ),
            Some(Commands::ListTargets(_)) => (
                false, false, false, false, false, false, false, false, false, false, false, false,
                false, true,
            ),
            Some(Commands::Dump(args)) => match args.phase {
                DumpPhase::Ast => (
                    false, false, false, true, false, false, false, false, false, false, false,
                    false, false, false,
                ),
                DumpPhase::Desugared => (
                    false, false, false, false, true, false, false, false, false, false, false,
                    false, false, false,
                ),
                DumpPhase::Cooked => (
                    false, false, false, false, false, true, false, false, false, false, false,
                    false, false, false,
                ),
                DumpPhase::Split => (
                    false, false, false, false, false, false, true, false, false, false, false,
                    false, false, false,
                ),
                DumpPhase::Inlined => (
                    false, false, false, false, false, false, false, true, false, false, false,
                    false, false, false,
                ),
                DumpPhase::Pruned => (
                    false, false, false, false, false, false, false, false, true, false, false,
                    false, false, false,
                ),
                DumpPhase::Demands => (
                    false, false, false, false, false, false, false, false, false, true, false,
                    false, false, false,
                ),
                DumpPhase::Reflatten => (
                    false, false, false, false, false, false, false, false, false, false, true,
                    false, false, false,
                ),
                DumpPhase::Stg => (
                    false, false, false, false, false, false, false, false, false, false, false,
                    true, false, false,
                ),
                DumpPhase::Runtime => (
                    false, false, false, false, false, false, false, false, false, false, false,
                    false, true, false,
                ),
            },
            _ => (
                false, false, false, false, false, false, false, false, false, false, false, false,
                false, false,
            ),
        };

        // Extract format options
        let (format, format_width, format_write, format_check, format_reformat, format_indent) =
            match &cli.command {
                Some(Commands::Fmt(args)) => (
                    true,
                    args.width,
                    args.write,
                    args.check,
                    args.reformat,
                    args.indent,
                ),
                _ => (false, 80, false, false, false, 2),
            };

        // Extract LSP mode
        let lsp = matches!(cli.command, Some(Commands::Lsp));

        // Extract check mode
        let (check, check_strict) = match &cli.command {
            Some(Commands::Check(args)) => (true, args.strict),
            Some(Commands::Run(args)) => (false, args.strict),
            _ => (false, false),
        };

        // Extract doc mode
        let (doc_mode, doc_prelude, doc_format, doc_coverage_check, doc_output_dir) =
            match &cli.command {
                Some(Commands::Doc(args)) => (
                    true,
                    args.prelude || args.output_dir.is_some(),
                    args.format.clone(),
                    args.check_coverage,
                    args.output_dir.clone(),
                ),
                _ => (false, false, DocFormat::default(), false, None),
            };

        // Heap limit from common args (0 = unbounded)
        let heap_limit_mib = common.heap_limit();

        // Only `eu run` reports statistics (eu-85smg).
        let (statistics, statistics_file) = match &cli.command {
            Some(Commands::Run(args)) => (args.statistics, args.statistics_file.clone()),
            _ => (false, None),
        };

        let no_dce = match &cli.command {
            Some(Commands::Run(args)) => args.no_dce,
            _ => false,
        };

        let suppress_demand_analysis = match &cli.command {
            Some(Commands::Run(args)) => args.suppress_demand_analysis,
            _ => false,
        };

        // Extract seed from Run command
        let seed = match &cli.command {
            Some(Commands::Run(args)) => args.seed,
            _ => None,
        };

        // Extract error format from Run command
        let error_format = match &cli.command {
            Some(Commands::Run(args)) => args.error_format.clone(),
            _ => ErrorFormat::default(),
        };

        // Extract the raw-trace debug flag from Run command
        let debug_trace = match &cli.command {
            Some(Commands::Run(args)) => args.debug_trace,
            _ => false,
        };

        // Extract the profiling options from Run command
        let (profile, profile_top, profile_folded) = match &cli.command {
            Some(Commands::Run(args)) => (
                args.profile || args.profile_folded.is_some(),
                args.profile_top,
                args.profile_folded.clone(),
            ),
            _ => (false, DEFAULT_PROFILE_TOP, None),
        };

        // Extract trailing args from Run command
        let args = match &cli.command {
            Some(Commands::Run(run_args)) => run_args.args.clone(),
            _ => Vec::new(),
        };

        // Extract allow-io flag from Run or Test command
        let allow_io = match &cli.command {
            Some(Commands::Run(run_args)) => run_args.allow_io,
            Some(Commands::Test(test_args)) => test_args.allow_io,
            _ => false,
        };

        // Extract suppress-type-warnings flag from Run command
        let suppress_type_warnings = match &cli.command {
            Some(Commands::Run(run_args)) => run_args.suppress_type_warnings,
            _ => false,
        };

        // Extract the error code from the Error command (`eu error <CODE>`)
        let error_code = match &cli.command {
            Some(Commands::Error(args)) => Some(args.code.clone()),
            _ => None,
        };

        EucalyptOptions {
            lib_path: common.lib_path,
            no_prelude: common.no_prelude,
            debug: common.debug,
            statistics,
            statistics_file,
            target,
            output,
            evaluate,
            export_type,
            json,
            collect_as,
            name_inputs,
            quote_embed,
            quote_debug,
            open_browser,
            explain,
            version,
            list_targets,
            test,
            plan_only: test,
            parse,
            dump_desugared,
            dump_cooked,
            dump_split,
            dump_inlined,
            dump_pruned,
            dump_demands,
            dump_reflatten,
            dump_stg,
            dump_runtime,
            lsp,
            check,
            check_strict,
            doc_mode,
            doc_prelude,
            doc_format,
            doc_coverage_check,
            doc_output_dir,
            type_check: common.type_check,
            suppress_type_warnings,
            format,
            format_width,
            format_write,
            format_check,
            format_reformat,
            format_indent,
            no_dce,
            source_prelude: cli.source_prelude,
            error_format,
            debug_trace,
            profile,
            profile_top,
            profile_folded,
            stg_settings: StgSettings {
                heap_limit_mib,
                suppress_demand_analysis,
                ..StgSettings::default()
            },
            explicit_inputs,
            prologue_inputs: Vec::new(),
            epilogue_inputs: Vec::new(),
            args,
            seed,
            allow_io,
            error_code,
        }
    }
}

// Parsing logic to handle default subcommand
impl EucalyptCli {
    /// The index of the first argument that is neither an option nor an
    /// option's value, as `eu run` reads them: the subcommand, if the command
    /// line names one, or else a file.
    fn first_positional(args: &[OsString]) -> Option<usize> {
        let cli = Self::command();
        let run = cli.find_subcommand("run").expect("`run` is a subcommand");
        let takes_value = |matches: &dyn Fn(&clap::Arg) -> bool| {
            run.get_arguments()
                .any(|a| matches(a) && a.get_action().takes_values())
        };
        let mut i = 1;
        while i < args.len() {
            let arg = args[i].to_string_lossy();
            let value_follows = if arg == "--" {
                return None;
            } else if let Some(long) = arg.strip_prefix("--") {
                // `--name=value` matches no option's name, so takes nothing.
                takes_value(&|a| a.get_long() == Some(long))
            } else if arg.len() > 1 && arg.starts_with('-') {
                // In a cluster (`-Qt main`), the first letter that takes a
                // value takes the rest, or the next argument if none is left.
                let is_valued = |c: &char| takes_value(&|a| a.get_short() == Some(*c));
                arg.chars().skip(1).position(|c| is_valued(&c)) == Some(arg.chars().count() - 2)
            } else {
                return Some(i);
            };
            i += if value_follows { 2 } else { 1 };
        }
        None
    }

    pub fn parse_with_fallback() -> Self {
        // An argument need not be Unicode: clap reports one that is not, where
        // `std::env::args` panics.
        let args: Vec<OsString> = std::env::args_os().collect();

        // If no args after program name, just parse normally
        if args.len() <= 1 {
            return Self::parse();
        }

        // Check if first arg is a known subcommand or help/version flag
        const SUBCOMMANDS: &[&str] = &[
            "run",
            "test",
            "dump",
            "version",
            "explain",
            "list-targets",
            "fmt",
            "lsp",
            "check",
            "doc",
            "error",
            "help",
        ];

        // Rewrite --version/-V to the version subcommand so the
        // rich build banner from build-meta.yaml is shown instead
        // of clap's bare CARGO_PKG_VERSION.
        if args[1] == "--version" || args[1] == "-V" {
            let modified_args = vec![args[0].clone(), "version".into()];
            return Self::try_parse_from(modified_args).unwrap_or_else(|e| e.exit());
        }

        // A subcommand may follow options (`eu -Q run f.eu`), which belong to
        // it, or to `eu` itself: move it to the front so that clap reads both.
        if args[1..]
            .iter()
            .find(|a| *a != "--source-prelude")
            .is_some_and(|a| a == "--help" || a == "-h")
        {
            return Self::parse();
        }
        if let Some(i) = Self::first_positional(&args) {
            if args[i]
                .to_str()
                .is_some_and(|name| SUBCOMMANDS.contains(&name))
            {
                let mut reordered = args;
                if reordered[i] == "help" {
                    // It takes no options.
                    reordered.drain(1..i);
                } else {
                    reordered[1..=i].rotate_right(1);
                }
                return Self::parse_or_exit(reordered);
            }
        }

        // With no subcommand, assume the implicit `run`.
        // Inject `run` after the program name but before any flags or files.
        let mut modified_args = vec![args[0].clone(), "run".into()];
        modified_args.extend_from_slice(&args[1..]);

        Self::parse_or_exit(modified_args)
    }

    /// Parse `args`, or say what is wrong with them and exit.
    fn parse_or_exit(args: Vec<OsString>) -> Self {
        Self::try_parse_from(args)
            .and_then(Self::checked)
            .unwrap_or_else(|e| e.exit())
    }

    /// Refuse what clap has no way to express.
    fn checked(self) -> Result<Self, clap::Error> {
        if let Some(Commands::Dump(args)) = &self.command {
            let form = match args.phase {
                DumpPhase::Ast => "syntax trees",
                DumpPhase::Stg | DumpPhase::Runtime => "STG",
                DumpPhase::Demands => "demand annotations",
                DumpPhase::Reflatten => "the reflattened form",
                DumpPhase::Desugared
                | DumpPhase::Cooked
                | DumpPhase::Split
                | DumpPhase::Inlined
                | DumpPhase::Pruned => return Ok(self),
            };
            if args.quote_embed {
                return Err(Self::command().error(
                    clap::error::ErrorKind::ArgumentConflict,
                    format!(
                        "--embed is not supported yet for {form}, only for the desugared, \
                         cooked, split, inlined and pruned phases"
                    ),
                ));
            }
        }
        Ok(self)
    }
}

/// Standard input as an input.
fn stdin_input() -> Input {
    Input::from(Locator::StdIn)
}

/// Whether `expression`, or a file it imports, imports standard input, in a
/// form of its own. Eucalypt source that it imports from a pipe can be read only
/// once, by the run, so standard input is left to that source.
fn may_import_stdin(expression: &str, lib_path: &[PathBuf]) -> bool {
    use rowan::ast::AstNode;
    let parsed = crate::syntax::rowan::parse_expr(expression);
    let imports = crate::syntax::import::scrape_imports(parsed.tree().syntax());
    if imports.is_ok_and(|imports| imports.is_empty()) {
        return false;
    }
    // The current directory comes first, as it does when the expression is run.
    let lib_path = std::iter::once(PathBuf::from("."))
        .chain(lib_path.iter().cloned())
        .collect();
    let mut loader = crate::driver::source::SourceLoader::new(lib_path).without_imported_data();
    // An error here is reported when the expression is loaded to be run.
    let _ = loader.load(&Input::from(Locator::Cli(expression.to_string())));
    loader.may_import_stdin()
}

/// Whether standard input is piped and holds anything. An expression needs no
/// input, and `eu -e` is often run by a program that leaves standard input
/// empty. Standard input that cannot be read counts as holding something, so
/// that loading it reports why.
fn has_piped_text() -> bool {
    !std::io::stdin().is_terminal()
        && crate::common::input::read_stdin().map_or(true, |text| !text.trim().is_empty())
}

impl EucalyptOptions {
    /// If the user has specified an evaluand (`-e`), we render a
    /// fragment rather than doc
    pub fn is_fragment(&self) -> bool {
        self.evaluate.is_some()
    }

    pub fn evaluand(&self) -> Option<&String> {
        self.evaluate.as_ref()
    }

    pub fn collection(&self) -> Option<&String> {
        self.collect_as.as_ref()
    }

    pub fn name_inputs(&self) -> bool {
        self.name_inputs
    }

    pub fn explain(&self) -> bool {
        self.explain
    }

    /// The code argument to `eu error <CODE>`, if this invocation is that
    /// subcommand.
    pub fn error_code(&self) -> Option<&str> {
        self.error_code.as_deref()
    }

    pub fn parse_only(&self) -> bool {
        self.parse
    }

    pub fn dump_desugared(&self) -> bool {
        self.dump_desugared
    }

    pub fn dump_cooked(&self) -> bool {
        self.dump_cooked
    }

    pub fn dump_split(&self) -> bool {
        self.dump_split
    }

    pub fn dump_inlined(&self) -> bool {
        self.dump_inlined
    }

    pub fn dump_pruned(&self) -> bool {
        self.dump_pruned
    }

    pub fn dump_demands(&self) -> bool {
        self.dump_demands
    }

    pub fn dump_reflatten(&self) -> bool {
        self.dump_reflatten
    }

    pub fn dump_stg(&self) -> bool {
        self.dump_stg
    }

    pub fn dump_runtime(&self) -> bool {
        self.dump_runtime
    }

    pub fn format(&self) -> bool {
        self.format
    }

    pub fn format_width(&self) -> usize {
        self.format_width
    }

    pub fn format_write(&self) -> bool {
        self.format_write
    }

    pub fn format_check(&self) -> bool {
        self.format_check
    }

    pub fn format_reformat(&self) -> bool {
        self.format_reformat
    }

    pub fn format_indent(&self) -> usize {
        self.format_indent
    }

    pub fn list_targets(&self) -> bool {
        self.list_targets
    }

    pub fn show_version(&self) -> bool {
        self.version
    }

    pub fn test(&self) -> bool {
        self.test
    }

    /// True during test plan analysis (discovering targets); false during
    /// test execution.  When true, `prepare()` returns after desugaring
    /// without running cook/eliminate/inline.
    pub fn plan_only(&self) -> bool {
        self.plan_only
    }

    pub fn lsp(&self) -> bool {
        self.lsp
    }

    pub fn check(&self) -> bool {
        self.check
    }

    pub fn check_strict(&self) -> bool {
        self.check_strict
    }

    pub fn type_check(&self) -> bool {
        self.type_check
    }

    pub fn suppress_type_warnings(&self) -> bool {
        self.suppress_type_warnings
    }

    pub fn no_dce(&self) -> bool {
        self.no_dce
    }

    pub fn doc_mode(&self) -> bool {
        self.doc_mode
    }

    pub fn doc_prelude(&self) -> bool {
        self.doc_prelude
    }

    pub fn doc_format(&self) -> &DocFormat {
        &self.doc_format
    }

    pub fn doc_coverage_check(&self) -> bool {
        self.doc_coverage_check
    }

    pub fn doc_output_dir(&self) -> Option<&PathBuf> {
        self.doc_output_dir.as_ref()
    }

    pub fn run(&self) -> bool {
        !self.explain
            && !self.list_targets
            && !self.test
            && !self.parse
            && !self.dump_desugared
            && !self.dump_cooked
            && !self.dump_split
            && !self.dump_inlined
            && !self.dump_pruned
            && !self.dump_demands
            && !self.dump_reflatten
            && !self.dump_stg
            && !self.dump_runtime
            && !self.format
            && !self.lsp
            && !self.check
            && !self.doc_mode
    }

    /// True when the invocation merely inspects/prints a compiled unit's
    /// intermediate representation (any `eu dump <phase>` command) rather
    /// than evaluating it.
    ///
    /// Such inspection embeds the whole compiled unit — including the `__io`
    /// pseudoblock — into its output.  Capturing the real process environment
    /// there would leak any secrets held in env vars (e.g. `ANTHROPIC_API_KEY`)
    /// into dump output that is routinely pasted into bug reports, CI logs and
    /// chat transcripts.  When this is set the loader (and the runtime-globals
    /// override for the blob path) build a sanitised, deterministic `__io`
    /// (empty env, epoch 0, seed 0, UTC).  Env/time/seed capture only matters
    /// for eval/run, which is unaffected.
    pub fn inspects_ir(&self) -> bool {
        self.parse
            || self.dump_desugared
            || self.dump_cooked
            || self.dump_split
            || self.dump_inlined
            || self.dump_pruned
            || self.dump_demands
            || self.dump_reflatten
            || self.dump_stg
            || self.dump_runtime
    }

    pub fn target(&self) -> Option<&str> {
        self.target.as_deref()
    }

    pub fn debug(&self) -> bool {
        self.debug
    }

    pub fn prologue_inputs(&self) -> &[Input] {
        &self.prologue_inputs
    }

    pub fn explicit_inputs(&self) -> &[Input] {
        &self.explicit_inputs
    }

    pub fn epilogue_inputs(&self) -> &[Input] {
        &self.epilogue_inputs
    }

    /// Every input, in the order they are merged.
    ///
    /// A prelude named among the explicit inputs is merged before the rest
    /// of them: it only supplies names, as it does when it is compiled in,
    /// and the inputs named before it use them too.
    pub fn inputs(&self) -> Vec<Input> {
        let prelude = Input::new(Locator::Resource("prelude".to_string()), None, "eu");
        let mut inputs = self.prologue_inputs.clone();
        if self.explicit_inputs.contains(&prelude) && !inputs.contains(&prelude) {
            inputs.push(prelude.clone());
        }
        inputs.extend(
            self.explicit_inputs
                .iter()
                .filter(|i| **i != prelude)
                .cloned(),
        );
        inputs.extend_from_slice(&self.epilogue_inputs);
        inputs
    }

    pub fn lib_path(&self) -> &[PathBuf] {
        &self.lib_path
    }

    pub fn output(&self) -> Option<&PathBuf> {
        self.output.as_ref()
    }

    pub fn export_type(&self) -> Option<&String> {
        self.export_type.as_ref()
    }

    pub fn quote_embed(&self) -> bool {
        self.quote_embed
    }

    pub fn quote_debug(&self) -> bool {
        self.quote_debug
    }

    pub fn open_browser(&self) -> bool {
        self.open_browser
    }

    pub fn statistics(&self) -> bool {
        self.statistics
    }

    pub fn statistics_file(&self) -> Option<&PathBuf> {
        self.statistics_file.as_ref()
    }

    pub fn stg_settings(&self) -> &StgSettings {
        &self.stg_settings
    }

    /// Get the command-line arguments passed after --
    pub fn args(&self) -> &[String] {
        &self.args
    }

    /// Get the seed for random number generation
    pub fn seed(&self) -> Option<i64> {
        self.seed
    }

    /// Whether IO monad operations (shell execution) are permitted
    pub fn allow_io(&self) -> bool {
        self.allow_io
    }

    /// Whether type warnings should be treated as hard errors
    /// Get the error output format
    pub fn error_format(&self) -> &ErrorFormat {
        &self.error_format
    }

    /// Whether `--profile` (or `--profile-folded`) is on.
    pub fn profile(&self) -> bool {
        self.profile
    }

    /// Rows in the `--profile` table.
    pub fn profile_top(&self) -> usize {
        self.profile_top
    }

    /// The `--profile-folded` output file, if any.
    pub fn profile_folded(&self) -> Option<&PathBuf> {
        self.profile_folded.as_ref()
    }

    /// Whether to dump the raw, uncurated continuation-stack trace on
    /// execution errors instead of the default curated trace
    /// (design spec §4.3, eu-1tkk.7.12)
    pub fn debug_trace(&self) -> bool {
        self.debug_trace
    }

    /// Parse command line arguments using the new clap v4 structure
    pub fn from_args() -> Self {
        let cli = EucalyptCli::parse_with_fallback();
        let mut options = EucalyptOptions::from(cli);
        if let Some(expression) = &options.evaluate {
            if options.explicit_inputs.is_empty()
                && !may_import_stdin(expression, &options.lib_path)
                && has_piped_text()
            {
                options.prepend_input(stdin_input());
            }
        }
        options
            .process_defaults()
            .expect("failed to process CLI defaults");
        options
    }

    /// Set up options for a test
    pub fn for_test(mut self, target: String, format: String) -> Self {
        self.target = if target.is_empty() {
            None
        } else {
            Some(target)
        };
        self.export_type = Some(format);
        // Clear plan_only so that prepare() runs the full pipeline
        // (cook, eliminate, inline) for test execution.
        self.plan_only = false;
        self
    }

    pub fn with_explicit_inputs(mut self, inputs: Vec<Input>) -> Self {
        self.explicit_inputs = inputs;
        self
    }

    pub fn with_target(mut self, target: Option<String>) -> Self {
        self.target = target;
        self
    }

    pub fn with_collect_as(mut self, collect_as: Option<String>) -> Self {
        self.collect_as = collect_as;
        self
    }

    pub fn with_lib_path(mut self, lib_path: Vec<PathBuf>) -> Self {
        self.lib_path = lib_path;
        self
    }

    pub fn with_output(mut self, output: PathBuf) -> Self {
        self.output = Some(output);
        self
    }

    pub fn without_output(mut self) -> Self {
        self.output = None;
        self
    }

    pub fn with_export_type(mut self, format: String) -> Self {
        self.export_type = Some(format);
        self
    }

    pub fn without_prelude(mut self) -> Self {
        self.no_prelude = true;
        self
    }

    pub fn with_debug(mut self) -> Self {
        self.debug = true;
        self
    }

    pub fn with_seed(mut self, seed: i64) -> Self {
        self.seed = Some(seed);
        self
    }

    /// Enable IO monad operations (shell execution) for this run.
    pub fn with_allow_io(mut self) -> Self {
        self.allow_io = true;
        self
    }

    /// Enable test mode for the STG machine so that `__EXPECT`
    /// failures return `false` instead of panicking.
    pub fn with_test_mode(mut self) -> Self {
        self.stg_settings.test_mode = true;
        self
    }

    /// Evaluate `evaluand` against the inputs (`-e`)
    pub fn with_evaluand<S: Into<String>>(mut self, evaluand: S) -> Self {
        self.evaluate = Some(evaluand.into());
        self
    }

    pub fn build(mut self) -> Self {
        self.process_defaults()
            .expect("failed to process option defaults");
        self
    }

    /// Prepend an input if it is not already in the input list
    fn prepend_input(&mut self, input: Input) {
        // An explicit input stands in for the default one, except that one
        // `--collect-as` collects does not leave its names in scope.
        let in_scope =
            self.collection().is_none() && self.explicit_inputs.iter().any(|i| i == &input);
        if !in_scope && !self.prologue_inputs.iter().any(|i| i == &input) {
            self.prologue_inputs.insert(0, input);
        }
    }

    /// Insert extra items into lib path and inputs, reconcile
    /// shortcut options
    pub fn process_defaults(&mut self) -> Result<(), EucalyptError> {
        // Version is provided by reading eu.build.banner
        if self.show_version() {
            self.evaluate = Some("eu.build.banner".to_string());
            self.export_type = Some("text".to_string());
            self.no_prelude = false;
        }

        // if an output file is specified, default an export type if
        // not set
        if let Some(outfile) = self.output() {
            if self.export_type.is_none() {
                let format = match outfile.extension().and_then(|s| s.to_str()) {
                    Some("yaml") | Some("yml") => Some("yaml".to_string()),
                    Some("json") => Some("json".to_string()),
                    Some("txt") => Some("text".to_string()),
                    Some("edn") => Some("edn".to_string()),
                    Some("toml") => Some("toml".to_string()),
                    _ => None,
                };
                self.export_type = format;
            }
        }

        // The explicit -j json flag overrides all other export
        // settings
        if self.json {
            self.export_type = Some("json".to_string());
        }

        // add current working directory as a lib path
        match std::env::current_dir() {
            Ok(cwd) => self.lib_path.insert(0, cwd),
            Err(e) => {
                eprintln!(
                    "{}",
                    self.error_format.unlocated_with_help(
                        JsonLevel::Warning,
                        &format!("cannot access current directory ({e}); file imports may fail"),
                        &[
                            "this often happens after a git operation deletes and recreates a directory",
                            "try `cd .` or `cd $PWD` to refresh your shell's directory handle",
                        ],
                    )
                );
            }
        }

        // For pipes, default json stdin (`from_args` decides for `-e`)
        if self.explicit_inputs.is_empty()
            && self.evaluate.is_none()
            && !std::io::stdin().is_terminal()
        {
            self.prepend_input(stdin_input());
        }

        // add prelude by default
        if !self.no_prelude {
            self.prepend_input(Input::new(
                Locator::Resource("prelude".to_string()),
                None,
                "eu",
            ));
        }

        // add build metadata as __build and io data as __io
        self.prepend_input(Input::new(
            Locator::Resource("build-meta".to_string()),
            Some("__build".to_string()),
            "yaml",
        ));
        self.prepend_input(Input::new(
            Locator::Pseudo("io".to_string()),
            Some("__io".to_string()),
            "core",
        ));
        // add command-line arguments as __args
        self.prepend_input(Input::new(
            Locator::Pseudo("args".to_string()),
            Some("__args".to_string()),
            "core",
        ));

        // Add CLI evaluand as final input if it exists
        if let Some(evaluand) = &self.evaluate {
            self.epilogue_inputs
                .push(Input::from(Locator::Cli(evaluand.to_string())));
        }

        // Set default STG settings based on debug & other settings
        self.stg_settings.generate_annotations = true;
        if self.debug() {
            self.stg_settings.trace_steps = true;
        }
        if self.is_fragment() && self.stg_settings.render_type != RenderType::Headless {
            self.stg_settings.render_type = RenderType::RenderFragment;
        }

        Ok(())
    }

    /// Produce a dry run explanation of the selected options
    pub fn explanation(&self) -> String {
        let mut explanation = String::new();

        // command
        explanation.push_str("Eucalypt will ");
        if self.version {
            explanation.push_str("print its own version");
        } else if self.list_targets {
            explanation.push_str("list the targets available in the inputs");
        } else if self.test {
            explanation
                .push_str("evaluate the inputs (or all inputs in the directory) in test mode");
        } else if self.parse {
            explanation.push_str("parse the inputs into syntax trees and dump to standard out");
        } else if self.dump_desugared {
            explanation.push_str("parse inputs and translate to initial core representation then dump to standard out");
        } else if self.dump_cooked {
            explanation.push_str("parse inputs, translate to core, resolve operator precedence and dump to standard out");
        } else if self.dump_split {
            explanation.push_str("parse inputs, translate to core, cook, and split LetRec scopes via SCC decomposition then dump to standard out");
        } else if self.dump_inlined {
            explanation.push_str("process inputs up to inlining then dump to standard out");
        } else if self.dump_pruned {
            explanation.push_str(
                "process inputs and simplify to final core representation and dump to standard out",
            );
        } else if self.dump_demands {
            explanation.push_str("process inputs through core phase, run demand analysis, and dump annotated core to standard out");
        } else if self.dump_reflatten {
            explanation.push_str("process inputs through demand analysis, re-flatten nested Let scopes, and dump to standard out");
        } else if self.dump_stg {
            explanation.push_str("process inputs through core phase and compile to STG code and dump to standard out");
        } else if self.dump_runtime {
            explanation.push_str("dump all STG intrinsic functions to standard out");
        } else {
            explanation.push_str("evaluate the inputs in production mode");
        }
        explanation.push_str("\n\n");

        // targets
        if let Some(t) = &self.target {
            explanation.push_str(&format!("Target: {t}\n\n"));
        }
        if let Some(e) = &self.evaluate {
            explanation.push_str(&format!("Evaluand: {e}\n\n"));
        }

        // output
        let o = self
            .output
            .as_ref()
            .and_then(|p| p.to_str())
            .unwrap_or("stdout");
        let f = self
            .export_type
            .clone()
            .unwrap_or_else(|| "yaml".to_string());
        explanation.push_str(&format!("Render output: {f} to {o}\n\n"));

        // inputs
        explanation.push_str("Inputs:\n");
        for i in &self.prologue_inputs {
            explanation.push_str(&format!(" • {i}\n"));
        }
        if let Some(name) = self.collection() {
            explanation.push_str(&format!(" • {name}=\n"));
        }
        for i in &self.explicit_inputs {
            if self.collection().is_some() {
                explanation.push_str("  ");
            }
            explanation.push_str(&format!(" • {i}\n"));
        }
        for i in &self.epilogue_inputs {
            explanation.push_str(&format!(" • {i}\n"));
        }
        explanation.push('\n');

        // library path
        if !self.lib_path.is_empty() {
            explanation.push_str("Library path:\n");
            for p in &self.lib_path {
                explanation.push_str(&format!(" • {}\n", p.as_path().to_str().unwrap_or("?")));
            }
        }
        explanation.push('\n');

        // options
        if self.no_prelude
            || self.debug
            || self.no_dce
            || self.quote_embed
            || self.quote_debug
            || self.statistics
        {
            explanation.push_str("Other options:\n");
        }
        if self.no_prelude {
            explanation.push_str(" • the standard prelude is excluded\n")
        }
        if self.debug {
            explanation.push_str(" • debug mode is ON \n")
        }
        if self.no_dce {
            explanation.push_str(" • dead code elimination is DISABLED\n")
        }
        if self.quote_embed {
            explanation.push_str(" • dumps will use embedding format \n")
        }
        if self.quote_debug {
            explanation.push_str(" • dumps will use debug format \n")
        }
        if self.statistics {
            explanation.push_str(" • print statistics to stderr")
        }

        explanation
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse_cli(args: &[&str]) -> EucalyptCli {
        let mut full = vec!["eu"];
        full.extend_from_slice(args);
        EucalyptCli::try_parse_from(full).expect("should parse")
    }

    fn parse_opts(args: &[&str]) -> EucalyptOptions {
        let cli = parse_cli(args);
        EucalyptOptions::from(cli)
    }

    #[test]
    fn run_with_file() {
        let cli = parse_cli(&["run", "file.eu"]);
        assert!(matches!(cli.command, Some(Commands::Run(_))));
        if let Some(Commands::Run(args)) = cli.command {
            assert_eq!(args.files, vec!["file.eu"]);
        }
    }

    #[test]
    fn run_with_eval() {
        let cli = parse_cli(&["run", "-e", "1+1"]);
        if let Some(Commands::Run(args)) = cli.command {
            assert_eq!(args.evaluate.as_deref(), Some("1+1"));
        }
    }

    #[test]
    fn run_heap_limit_default() {
        let opts = parse_opts(&["run", "file.eu"]);
        assert_eq!(opts.stg_settings.heap_limit_mib, Some(32768));
    }

    #[test]
    fn run_heap_limit_zero_is_unbounded() {
        let opts = parse_opts(&["run", "--heap-limit-mib=0", "file.eu"]);
        assert_eq!(opts.stg_settings.heap_limit_mib, None);
    }

    #[test]
    fn run_heap_limit_custom() {
        let opts = parse_opts(&["run", "--heap-limit-mib=100", "file.eu"]);
        assert_eq!(opts.stg_settings.heap_limit_mib, Some(100));
    }

    #[test]
    fn run_statistics_flag() {
        let opts = parse_opts(&["run", "-S", "file.eu"]);
        assert!(opts.statistics);
    }

    #[test]
    fn run_debug_flag() {
        let opts = parse_opts(&["run", "-d", "file.eu"]);
        assert!(opts.debug);
    }

    #[test]
    fn run_no_prelude_flag() {
        let opts = parse_opts(&["run", "-Q", "file.eu"]);
        assert!(opts.no_prelude);
    }

    #[test]
    fn run_allow_io_flag() {
        let opts = parse_opts(&["run", "-I", "file.eu"]);
        assert!(opts.allow_io);
    }

    #[test]
    fn run_multiple_flags() {
        let opts = parse_opts(&["run", "-d", "-S", "--heap-limit-mib=100", "file.eu"]);
        assert!(opts.debug);
        assert!(opts.statistics);
        assert_eq!(opts.stg_settings.heap_limit_mib, Some(100));
    }

    #[test]
    fn run_export_json_shortcut() {
        let opts = parse_opts(&["run", "-j", "file.eu"]);
        assert!(opts.json);
    }

    #[test]
    fn run_seed() {
        let opts = parse_opts(&["run", "--seed=42", "file.eu"]);
        assert_eq!(opts.seed, Some(42));
    }

    #[test]
    fn run_no_dce() {
        let opts = parse_opts(&["run", "--no-dce", "file.eu"]);
        assert!(opts.no_dce);
    }

    #[test]
    fn test_subcommand() {
        let cli = parse_cli(&["test", "file.eu"]);
        assert!(matches!(cli.command, Some(Commands::Test(_))));
    }

    #[test]
    fn test_allow_io() {
        let opts = parse_opts(&["test", "-I", "file.eu"]);
        assert!(opts.allow_io);
    }

    #[test]
    fn test_mode_flags() {
        let opts = parse_opts(&["test", "file.eu"]);
        assert!(opts.test);
    }

    #[test]
    fn dump_stg() {
        let opts = parse_opts(&["dump", "stg", "file.eu"]);
        assert!(opts.dump_stg);
    }

    #[test]
    fn check_strict() {
        let opts = parse_opts(&["check", "--strict", "file.eu"]);
        assert!(opts.check);
        assert!(opts.check_strict);
    }

    #[test]
    fn lsp_mode() {
        let opts = parse_opts(&["lsp"]);
        assert!(opts.lsp);
    }

    #[test]
    fn options_from_run_has_correct_inputs() {
        let opts = parse_opts(&["run", "file.eu"]);
        assert_eq!(opts.explicit_inputs.len(), 1);
    }

    /// The order of the inputs, by locator.
    fn merge_order(args: &[&str]) -> Vec<String> {
        let mut opts = parse_opts(args);
        opts.process_defaults().unwrap();
        opts.inputs()
            .iter()
            .map(|i| i.locator().to_string())
            .collect()
    }

    #[test]
    fn a_named_prelude_is_merged_before_the_other_explicit_inputs() {
        let default_order = merge_order(&["run", "a.eu", "b.eu"]);
        assert!(default_order[3].contains("prelude"), "{default_order:?}");
        for named in [
            merge_order(&["run", "a.eu", "b.eu", "resource:prelude"]),
            merge_order(&["run", "a.eu", "resource:prelude", "b.eu"]),
            merge_order(&["run", "-Q", "a.eu", "b.eu", "resource:prelude"]),
        ] {
            assert_eq!(named, default_order);
        }
    }

    #[test]
    fn test_heap_limit_default() {
        let opts = parse_opts(&["test", "file.eu"]);
        assert_eq!(opts.stg_settings.heap_limit_mib, Some(32768));
    }

    #[test]
    fn test_heap_limit_zero_is_unbounded() {
        let opts = parse_opts(&["test", "--heap-limit-mib=0", "file.eu"]);
        assert_eq!(opts.stg_settings.heap_limit_mib, None);
    }

    #[test]
    fn test_debug_flag() {
        let opts = parse_opts(&["test", "-d", "file.eu"]);
        assert!(opts.debug);
    }

    #[test]
    fn test_rejects_statistics_flags() {
        for args in [
            ["eu", "test", "-S", "file.eu"],
            ["eu", "test", "--statistics", "file.eu"],
            ["eu", "test", "--statistics-file=s.json", "file.eu"],
        ] {
            assert!(
                EucalyptCli::try_parse_from(args).is_err(),
                "{args:?} should be rejected"
            );
        }
    }

    #[test]
    fn test_no_prelude_flag() {
        let opts = parse_opts(&["test", "-Q", "file.eu"]);
        assert!(opts.no_prelude);
    }

    #[test]
    fn test_lib_path_flag() {
        let opts = parse_opts(&["test", "-L", "/some/path", "file.eu"]);
        assert_eq!(opts.lib_path, vec![std::path::PathBuf::from("/some/path")]);
    }

    // --source-prelude is a global flag: it must be accepted wherever it appears.

    #[test]
    fn source_prelude_after_run() {
        let opts = parse_opts(&["run", "--source-prelude", "file.eu"]);
        assert!(opts.source_prelude);
    }

    #[test]
    fn source_prelude_after_dump_phase() {
        let opts = parse_opts(&["dump", "stg", "--source-prelude", "file.eu"]);
        assert!(opts.source_prelude);
        assert!(opts.dump_stg);
    }

    #[test]
    fn source_prelude_before_dump_subcommand() {
        // --source-prelude before the subcommand name must be handled by
        // parse_with_fallback's global-flag scanning logic.  This exercises
        // the `EucalyptCli::try_parse_from` path directly.
        let cli = EucalyptCli::try_parse_from(["eu", "--source-prelude", "dump", "stg", "file.eu"])
            .expect("should parse --source-prelude before dump subcommand");
        assert!(cli.source_prelude);
        assert!(matches!(cli.command, Some(Commands::Dump(_))));
    }

    #[test]
    fn a_subcommand_is_found_after_options() {
        let find = |line: &str| {
            let args: Vec<OsString> = line.split(' ').map(OsString::from).collect();
            EucalyptCli::first_positional(&args).map(|i| args[i].clone())
        };
        for line in [
            "eu run f.eu",
            "eu -Q run f.eu",
            "eu -Qj run f.eu",
            "eu -L lib run f.eu",
            "eu -Llib run f.eu",
            "eu -Qt main run f.eu",
            "eu --target main run f.eu",
            "eu --target=main run f.eu",
            "eu --source-prelude run f.eu",
        ] {
            assert_eq!(find(line), Some("run".into()), "{line}");
        }
        // The value of an option is not a subcommand.
        assert_eq!(find("eu -t run f.eu"), Some("f.eu".into()));
        assert_eq!(find("eu -e run"), None);
        assert_eq!(find("eu - run"), Some("-".into()));
        assert_eq!(find("eu -Q -- run"), None);
    }

    #[test]
    fn source_prelude_before_run_subcommand() {
        let cli = EucalyptCli::try_parse_from(["eu", "--source-prelude", "run", "file.eu"])
            .expect("should parse --source-prelude before run subcommand");
        assert!(cli.source_prelude);
        assert!(matches!(cli.command, Some(Commands::Run(_))));
    }
}

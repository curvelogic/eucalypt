//! `cargo xtask` — development automation for eucalypt.
//!
//! ## Commands
//!
//! - `cargo xtask prelude-compile` — compile `lib/prelude.eu` and write
//!   the pre-compiled prelude blob to `lib/prelude.blob`.
//! - `cargo xtask highlight-html FILE.eu...` — render eucalypt source to a
//!   standalone highlighted HTML page (see `highlight_html.rs`).
//!
//! The blob itself is built in the main crate, by
//! `eucalypt::driver::prelude_blob`; `prelude-compile` only writes it out.

use std::{path::PathBuf, time::Instant};

use anyhow::{bail, Context, Result};
use eucalypt::{
    driver::prelude_blob::build_prelude_blob,
    eval::stg::wire_format::{BLOB_PATH, PRELUDE_SOURCE_PATH},
};

mod diag_snapshot;
mod engine_ab;
mod highlight_html;

fn main() -> Result<()> {
    let mut args = std::env::args().skip(1);
    match args.next().as_deref() {
        Some("prelude-compile") => cmd_prelude_compile(),
        Some("engine-ab") => engine_ab::run(&mut args),
        Some("diag-snapshot") => diag_snapshot::run(&mut args),
        Some("highlight-html") => highlight_html::run(&mut args),
        Some(cmd) => bail!("unknown xtask command: {cmd}"),
        None => {
            eprintln!("Usage: cargo xtask <command>");
            eprintln!("Commands:");
            eprintln!("  prelude-compile   Compile lib/prelude.eu → lib/prelude.blob");
            eprintln!("  engine-ab         Run the engine A/B suite; append results.jsonl");
            eprintln!("  engine-ab --check Flag regressions vs the previous ledger run");
            eprintln!(
                "  diag-snapshot     Golden diagnostic snapshots (--bless/--capture/--compare)"
            );
            eprintln!("  highlight-html    Render .eu files to highlighted HTML (tree-sitter)");
            std::process::exit(1);
        }
    }
}

// ── prelude-compile ───────────────────────────────────────────────────────────

/// Compile `lib/prelude.eu` in the workspace and write the blob to
/// `lib/prelude.blob`.
fn cmd_prelude_compile() -> Result<()> {
    let workspace_root = workspace_root()?;
    let prelude_src = workspace_root.join(PRELUDE_SOURCE_PATH);
    let blob_out = workspace_root.join(BLOB_PATH);

    println!("Compiling prelude: {}", prelude_src.display());
    let t_start = Instant::now();

    let build = build_prelude_blob(&workspace_root, &mut |line| println!("  {line}"))?;
    if build.type_warnings > 0 {
        eprintln!(
            "  {} type-check warning(s) (non-fatal)",
            build.type_warnings
        );
    }

    let bytes = build.blob.to_bytes().context("serialise PreludeBlob")?;
    std::fs::write(&blob_out, &bytes).with_context(|| format!("writing {}", blob_out.display()))?;

    let elapsed = t_start.elapsed();
    println!(
        "Wrote {} ({} bytes) in {:.2}s",
        blob_out.display(),
        bytes.len(),
        elapsed.as_secs_f64()
    );

    Ok(())
}

// ── Helpers ───────────────────────────────────────────────────────────────────

/// Find the workspace root by walking up from the xtask binary's directory.
fn workspace_root() -> Result<PathBuf> {
    // When run as `cargo xtask`, the working directory is the workspace root.
    let cwd = std::env::current_dir().context("current_dir")?;
    // Confirm there is a Cargo.toml (sanity check).
    if cwd.join("Cargo.toml").exists() {
        return Ok(cwd);
    }
    bail!("could not find workspace root (no Cargo.toml in {cwd:?})")
}

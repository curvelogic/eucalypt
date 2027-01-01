//! IO monad interpret loop for the bytecode engine (BV1; eu-lka7).
//!
//! Drives a [`BytecodeMachine`]: interprets the IO data constructors
//! (`IoReturn`, `IoBind`, `IoAction`, `IoFail`) that the machine yields on,
//! runs the shell-execution side effects (via the [`crate::driver::io_common`]
//! executor), and re-enters the machine with results. Values are [`BcValue`]s
//! navigated and synthesised via the `BytecodeMachine` io-run API.
//!
//! ## Recovering the action tag
//!
//! A metadata-annotated value has its `Meta` wrapper **stripped during
//! forcing** (a `Meta` reaching the top of an empty continuation stack flows
//! straight to its body — `machine::return_meta`), so the action tag
//! (`io-shell` / `io-exec` / `io-fail`) is gone by the time the spec block is
//! in WHNF. It is read from the metadata before forcing where the `Meta` is
//! statically visible. For parameterised (App-thunk) spec blocks it is
//! inferred from the evaluated field set, which is unambiguous for the
//! prelude IO actions: `io-exec` has an `args` field, `io-shell` has `cmd`
//! (no `args`), and `io-fail` has `message` (no `cmd`).

use std::collections::HashMap;

use crate::common::sourcemap::Smid;
use crate::driver::io_common::{run_spec, ActionSpec, IoRunError, SpecField};
use crate::driver::io_files::{file_action_from_fields, file_action_name, FileAction};
use crate::eval::bytecode::{BcValue, BytecodeMachine};
use crate::eval::error::ExecutionError;
use crate::eval::intrinsics;
use crate::eval::memory::infotable::InfoTable;
use crate::eval::memory::syntax::Native;
use crate::eval::stg::stream::register_producer;
use crate::eval::stg::tags::DataConstructor;

// ─── Spec-block evaluation ────────────────────────────────────────────────────

/// An action, ready to perform.
enum Action {
    Command(ActionSpec),
    File(FileAction),
}

/// Build an [`Action`] from an `IoAction` spec block by forcing it to WHNF
/// (a `Block`, metadata stripped) and evaluating each field.
fn evaluate_spec_block(
    machine: &mut BytecodeMachine<'_>,
    spec_block: BcValue,
) -> Result<Action, IoRunError> {
    // Recover the spec block's meta tag (`io-shell` / `io-exec` / `io-fail`)
    // statically, BEFORE forcing strips the `Meta` wrapper, so that dispatch
    // follows the actual tag even when a spec's field set disagrees with it
    // (e.g. `{:io-shell cmd: ..., args: []}`, eu-xqab). `None` for App-thunk
    // specs (`io.shell-with` / `io.exec-with`) whose `Meta` is not statically
    // visible — the policy then falls back to field inference.
    let tag = machine.peel_io_spec_tag(spec_block.clone());

    // The io call site, taken before any field is forced: forcing a field
    // moves the fallback register to wherever that value was defined. As
    // for `IoNotAllowed`, the fallback register holds the most recent
    // user-file location, which at the yield is the io call (eu-2f4c1).
    let call_site = machine.fallback_annotation();

    // Statically peel the `Meta` wrapper (see `BytecodeMachine::peel_io_spec`):
    // an inline spec block is a `let`-bound `Meta` whose body ref is relative
    // to the let frame, so it cannot be forced naively — we resolve the block
    // body against the container frame first. App-thunk specs pass through
    // unchanged. Then force the (block) body to WHNF.
    let body = machine.peel_io_spec(spec_block);
    let block = machine
        .evaluate_to_whnf_for_io(body)
        .map_err(IoRunError::from)?;

    // Read the raw (unevaluated) field value closures from the block.
    let raw_fields = machine
        .block_field_values(&block)
        .map_err(IoRunError::from)?;

    // Stash all field values before the per-field WHNF loop: each
    // `evaluate_to_whnf_for_io` runs the machine and may evacuate, leaving any
    // `BcValue` copies held on the Rust stack dangling. The stash is a GC root
    // set that the collector traces and updates. Push in reverse so the forward
    // pop order matches the field order.
    for (_, v) in raw_fields.iter().rev() {
        machine.stash_push(v.clone());
    }

    let mut eval_fields: HashMap<String, SpecField> = HashMap::new();
    for (n, (key, _)) in raw_fields.iter().enumerate() {
        // Fields still stashed after this one (drained on an early error).
        let remaining = raw_fields.len() - n - 1;
        let raw = machine.stash_pop();
        let whnf = force_field(machine, raw)?;

        let field = if machine.value_is_list(&whnf) {
            // Each element of a list (e.g. `args`) is forced and rendered. The
            // elements are stashed for the same reason as the fields.
            let count = stash_list_elements(machine, whnf)?;
            let mut parts: Vec<String> = Vec::with_capacity(count);
            for i in 0..count {
                let elem = machine.stash_peek(count - 1 - i);
                let elem_whnf = force_field(machine, elem)?;
                match machine.whnf_scalar_string(&elem_whnf) {
                    Some(s) => parts.push(s),
                    None => {
                        // An element with no scalar rendering is an error,
                        // not silently left out of the command (eu-2f4c1).
                        let found = machine.describe_non_scalar(&elem_whnf);
                        for _ in 0..count + remaining {
                            machine.stash_pop();
                        }
                        return Err(non_scalar_error(
                            call_site,
                            tag.as_deref(),
                            &eval_fields,
                            &raw_fields,
                            key,
                            Some(i),
                            found,
                        ));
                    }
                }
            }
            for _ in 0..count {
                machine.stash_pop();
            }
            SpecField::List(parts)
        } else {
            match machine.whnf_scalar_string(&whnf) {
                Some(s) => SpecField::Text(s),
                None => {
                    let found = machine.describe_non_scalar(&whnf);
                    for _ in 0..remaining {
                        machine.stash_pop();
                    }
                    return Err(non_scalar_error(
                        call_site,
                        tag.as_deref(),
                        &eval_fields,
                        &raw_fields,
                        key,
                        None,
                        found,
                    ));
                }
            }
        };
        eval_fields.insert(key.clone(), field);
    }

    if let Some(action) = file_action_from_fields(&eval_fields, call_site)? {
        return Ok(Action::File(action));
    }

    // Hand the recovered tag and evaluated fields to the policy, which owns tag
    // dispatch, timeout / stdin handling, required-cmd errors, and io-fail
    // wording.
    crate::driver::io_common::action_spec_from_fields(tag.as_deref(), &eval_fields, call_site)
        .map(Action::Command)
}

/// Perform a file action and put its result on the heap: for `io.read-file` and
/// `io.stat` the one value, and for the others a list, evaluated as far as its
/// first element.
fn file_result(
    machine: &mut BytecodeMachine<'_>,
    action: &FileAction,
    size_limit: Option<usize>,
) -> Result<BcValue, IoRunError> {
    let handle = register_producer(action.perform(size_limit)?);
    let idx = intrinsics::index("PRODUCER_NEXT")
        .ok_or_else(|| panic(machine, "PRODUCER_NEXT intrinsic not found in registry"))?;
    let next = machine.global_value(idx)?;
    let handle = machine.build_data(
        DataConstructor::BoxedNumber.tag(),
        &[BcValue::Native(Native::Num(handle.into()))],
    )?;
    let list = machine.build_apply1(next, handle)?;
    // The application is not updatable, so it is evaluated here, once, and not
    // where the result is used.
    let list = machine.evaluate_to_whnf_for_io(list)?;
    if action.gives_list() {
        return Ok(list);
    }
    let (elements, _) = machine.list_element_values(&list)?;
    elements
        .into_iter()
        .next()
        .ok_or_else(|| panic(machine, "a file action gave no value"))
}

/// Push the raw (unevaluated) elements of `list`, which is in WHNF, onto the
/// stash in order, and return how many there are.
///
/// Only the head of the list is evaluated so far: the rest of one built with
/// `++` or `map` is not, and stopping there would run a command without its
/// last arguments. `seqSpine` evaluates it to its end first, as ordinary
/// evaluation would, so a list read from a stream is still whole for its next
/// reader.
fn stash_list_elements(
    machine: &mut BytecodeMachine<'_>,
    list: BcValue,
) -> Result<usize, IoRunError> {
    let idx = intrinsics::index("seqSpine")
        .ok_or_else(|| panic(machine, "seqSpine intrinsic not found in registry"))?;
    machine.stash_push(list);
    let seq_spine = machine.global_value(idx).map_err(IoRunError::from)?;
    let list = machine.stash_peek(0);
    let forced = machine
        .build_apply1(seq_spine, list)
        .map_err(IoRunError::from)?;
    machine
        .evaluate_to_whnf_for_io(forced)
        .map_err(IoRunError::from)?;

    let mut rest = Some(machine.stash_pop());
    let mut count = 0;
    while let Some(tail) = rest {
        // An evaluated tail may still be behind an indirection, which
        // evaluating it again follows.
        let tail = machine
            .evaluate_to_whnf_for_io(tail)
            .map_err(IoRunError::from)?;
        if !machine.value_is_list(&tail) {
            return Err(panic(machine, "an io action's list does not end in a list"));
        }
        let (elements, unevaluated) = machine
            .list_element_values(&tail)
            .map_err(IoRunError::from)?;
        count += elements.len();
        for element in elements {
            machine.stash_push(element);
        }
        rest = unevaluated;
    }
    Ok(count)
}

/// The error for a spec field (`element` is `None`) or an element of a
/// list-valued field that has no scalar rendering (eu-2f4c1). It names the
/// action and the offending value as the user wrote it: `io.exec`'s list is
/// `[cmd : args]`, so `args` element `i` is "argument i+1".
fn non_scalar_error(
    call_site: Smid,
    tag: Option<&str>,
    eval_fields: &HashMap<String, SpecField>,
    raw_fields: &[(String, BcValue)],
    field: &str,
    element: Option<usize>,
    found: String,
) -> IoRunError {
    let has = |k: &str| raw_fields.iter().any(|(key, _)| key == k);
    let action = match tag {
        // `file-op` comes before the path, so it has been evaluated.
        _ if file_action_name(eval_fields).is_some() => {
            file_action_name(eval_fields).unwrap_or("io")
        }
        Some("io-exec") => "io.exec",
        Some("io-shell") => "io.shell",
        Some("io-fail") => "io.fail",
        _ if has("args") => "io.exec",
        _ if has("cmd") => "io.shell",
        _ => "io",
    };
    let what = match (field, element) {
        ("args", Some(i)) => format!("argument {}", i + 1),
        ("cmd", None) => "the command".to_string(),
        (f, Some(i)) => format!("element {} of '{f}'", i + 1),
        (f, None) => format!("'{f}'"),
    };
    IoRunError::from(ExecutionError::IoSpecNotScalar(
        call_site,
        Box::new((action.to_string(), what, found)),
    ))
}

/// Force a spec-block field to WHNF, peeling a boxed scalar whose inner field
/// is still an unevaluated thunk (e.g. a `BoxedString` wrapping a format-expr).
fn force_field(machine: &mut BytecodeMachine<'_>, value: BcValue) -> Result<BcValue, IoRunError> {
    let whnf = machine
        .evaluate_to_whnf_for_io(value)
        .map_err(IoRunError::from)?;
    if let Some(inner) = machine.peel_box_inner(&whnf) {
        machine
            .evaluate_to_whnf_for_io(inner)
            .map_err(IoRunError::from)
    } else {
        Ok(whnf)
    }
}

// ─── IO monad interpret loop ──────────────────────────────────────────────────

/// Interpret the IO monad until an `IoReturn` or `IoFail` is reached.
///
/// The machine must be in the io-yielded state when this is called. Returns the
/// pure value from the final `IoReturn`.
///
/// Each bind whose action is still running has its continuation and world on
/// the stash, innermost on top, rather than a native stack frame: binds nested
/// to the left, as by a fold over a list, go as deep as the list is long.
pub fn io_run(
    machine: &mut BytecodeMachine<'_>,
    allow_io: bool,
    output_limit: Option<usize>,
) -> Result<BcValue, IoRunError> {
    let mut pending_binds = 0usize;
    loop {
        if !machine.io_yielded() {
            return Err(panic(
                machine,
                "bytecode io_run called on a non-yielded machine",
            ));
        }

        let tag = machine
            .yielded_io_tag()
            .ok_or_else(|| panic(machine, "bytecode io_run: machine yield has no IO tag"))?;
        let args = machine.yielded_io_args().ok_or_else(|| {
            panic(
                machine,
                "bytecode io_run: could not resolve IO constructor args",
            )
        })?;

        match DataConstructor::try_from(tag) {
            Ok(DataConstructor::IoReturn) => {
                // IoReturn(world=0, value=1)
                let value = args
                    .into_iter()
                    .nth(1)
                    .ok_or_else(|| panic(machine, "IoReturn missing value argument"))?;
                if pending_binds == 0 {
                    return Ok(value);
                }
                // The action of the innermost pending bind is done: apply the
                // bind's continuation to (value, world).
                pending_binds -= 1;
                machine.stash_push(value);
                let value = machine.stash_peek(0);
                let world = machine.stash_peek(1);
                let cont = machine.stash_peek(2);
                let cont_call = machine
                    .build_apply2(cont, value, world)
                    .map_err(IoRunError::from)?;
                machine.stash_pop(); // value
                machine.stash_pop(); // world
                machine.stash_pop(); // cont

                machine.stash_push(cont_call);
                let cont_call = machine.stash_peek(0);
                machine.resume(cont_call);
                machine.run(None).map_err(IoRunError::from)?;
                machine.stash_pop();
                // Loop back to inspect the new yield.
            }

            Ok(DataConstructor::IoFail) => {
                let call_site = machine.fallback_annotation();
                let error_value = args
                    .into_iter()
                    .nth(1)
                    .ok_or_else(|| panic(machine, "IoFail missing error argument"))?;
                let msg = machine
                    .evaluate_to_whnf_for_io(error_value)
                    .ok()
                    .and_then(|c| machine.whnf_scalar_string(&c))
                    .unwrap_or_else(|| "IO monad failure".to_string());
                return Err(IoRunError::Fail(call_site, msg));
            }

            Ok(DataConstructor::IoAction) => {
                // `io.fail` performs nothing: it stops with its message
                // whether or not IO is allowed.
                let fails = machine.peel_io_spec_tag(args[1].clone()).as_deref() == Some("io-fail");
                if !allow_io && !fails {
                    // The live annotation register has typically been reset
                    // to invalid by unstamped prelude code between the user
                    // call site and this yield point (io.shell/io.fail/etc.
                    // are prelude wrappers). The fallback register retains
                    // the most recent *user-file* location, which is the
                    // user call site in both prelude modes — see
                    // eu-1tkk.7.21 and eu-oaz72.202.
                    return Err(IoRunError::IoNotAllowed(machine.fallback_annotation()));
                }
                let world = args[0].clone();
                let spec_block = args[1].clone();

                // Stash world so it survives GC across the spec evaluation and
                // shell execution below.
                machine.stash_push(world);

                // World is still stashed as a GC root while the result is
                // built.
                let result_c = match evaluate_spec_block(machine, spec_block)? {
                    Action::Command(spec) => {
                        // Capture the source annotation before the shell call so
                        // timeout / command errors carry a source location.
                        let ann = machine.annotation();
                        let result = run_spec(&spec, output_limit, ann)?;
                        machine
                            .build_io_result_block(&result.stdout, &result.stderr, result.exit_code)
                            .map_err(IoRunError::from)?
                    }
                    Action::File(action) => file_result(machine, &action, output_limit)?,
                };

                // Wrap in IoReturn(world, result_block) and resume. Pop world
                // (GC-updated) only now that all allocation is complete.
                machine.stash_push(result_c);
                let result_c = machine.stash_pop();
                let world = machine.stash_pop();
                let io_return = machine
                    .build_io_return(world, result_c)
                    .map_err(IoRunError::from)?;

                machine.stash_push(io_return);
                let io_return = machine.stash_peek(0);
                machine.resume(io_return);
                machine.run(None).map_err(IoRunError::from)?;
                machine.stash_pop();
                // Loop back to inspect the new yield.
            }

            Ok(DataConstructor::IoBind) => {
                // IoBind(world=0, cont=1, action=2)
                let world = args[0].clone();
                let cont = args[1].clone();
                let action = args[2].clone();

                // Stash `cont` and `world` until the action is done.
                machine.stash_push(cont);
                machine.stash_push(world);

                // Apply world to the action (a PAP waiting for world,
                // e.g. io.return(42) = λworld.IoReturn(world, 42)).
                let world_ref = machine.stash_peek(0);
                let action_with_world = machine
                    .build_apply1(action, world_ref)
                    .map_err(IoRunError::from)?;

                machine.stash_push(action_with_world);
                let action_with_world = machine.stash_peek(0);
                machine.resume(action_with_world);
                machine.run(None).map_err(IoRunError::from)?;
                machine.stash_pop(); // action_with_world

                if !machine.io_yielded() {
                    machine.stash_pop(); // world
                    machine.stash_pop(); // cont
                    return Err(panic(
                        machine,
                        "IoBind action did not yield an IO constructor",
                    ));
                }

                // Loop back to run the action; its `IoReturn` takes up the
                // continuation.
                pending_binds += 1;
            }

            _ => {
                return Err(panic(
                    machine,
                    &format!("unexpected IO constructor tag: {tag}"),
                ));
            }
        }
    }
}

/// Build a `RENDER_DOC(value)` application thunk (the render entry point).
fn build_render_doc(machine: &BytecodeMachine<'_>, value: BcValue) -> Result<BcValue, IoRunError> {
    let idx = intrinsics::index("RENDER_DOC")
        .ok_or_else(|| panic(machine, "RENDER_DOC intrinsic not found in registry"))?;
    let render_global = machine.global_value(idx).map_err(IoRunError::from)?;
    machine
        .build_apply1(render_global, value)
        .map_err(IoRunError::from)
}

/// Apply the initial world token (unit) to an IO function and re-run so the
/// first IO constructor is produced and the machine yields. Returns `false` if
/// the closure is not a function (a plain document value) or if injection did
/// not result in an IO yield.
pub fn inject_world_and_run(machine: &mut BytecodeMachine<'_>) -> Result<bool, IoRunError> {
    let io_fn = machine.current();

    // Only inject world if the current value is a function (arity > 0). Plain
    // data values are rendered directly without world injection.
    let arity = match &io_fn {
        BcValue::Closure(c) => c.arity(),
        BcValue::Native(_) => 0,
    };
    if arity == 0 {
        return Ok(false);
    }

    let unit = machine.build_unit().map_err(IoRunError::from)?;
    let apply_c = machine
        .build_apply1(io_fn, unit)
        .map_err(IoRunError::from)?;
    machine.resume(apply_c);
    machine.run(None).map_err(IoRunError::from)?;

    Ok(machine.io_yielded())
}

/// Render the result of a headless evaluation that did not yield an IO
/// constructor: build `RENDER_DOC(value)` and re-run.
pub fn render_headless_result(machine: &mut BytecodeMachine<'_>) -> Result<Option<u8>, IoRunError> {
    let value = machine.current();
    let render_c = build_render_doc(machine, value)?;
    machine.resume(render_c);
    machine.run(None).map_err(IoRunError::from)
}

/// Run the IO monad interpret loop and render the final pure value. The main
/// integration point called from `eval.rs`.
pub fn io_run_and_render(
    machine: &mut BytecodeMachine<'_>,
    allow_io: bool,
    output_limit: Option<usize>,
) -> Result<Option<u8>, IoRunError> {
    let final_value = io_run(machine, allow_io, output_limit)?;
    let render_c = build_render_doc(machine, final_value)?;
    machine.resume(render_c);
    machine.run(None).map_err(IoRunError::from)
}

/// Construct a boxed `Panic` `IoRunError` carrying the machine's annotation.
fn panic(machine: &BytecodeMachine<'_>, msg: &str) -> IoRunError {
    IoRunError::MachineError(Box::new(ExecutionError::Panic(
        machine.annotation(),
        msg.to_string(),
    )))
}

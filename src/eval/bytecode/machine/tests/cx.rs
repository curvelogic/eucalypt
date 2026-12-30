//! Tests of the root frame `Rooted` built-ins work through
//! ([`crate::eval::machine::cx`]), on a machine of its own. What the borrow
//! checker refuses is tested in that module's documentation.

use super::*;
use crate::eval::machine::cx::{enter, Args, Cx, Handle, PeekNative, Walked, BUILDER_ALLOCATIONS};
use crate::eval::memory::dict::{DictKey, DictKeyList};
use crate::eval::memory::syntax::StgBuilder;

/// A machine that collects at every `every`th allocation point, moving
/// everything it can each time.
fn collecting_machine(every: u64) -> BytecodeMachine<'static> {
    let (prog, root, gforms) = encode(&dsl::atom(dsl::num(5)), &[]);
    let mut m = bare_machine(prog, root, &gforms);
    m.state.current = BcValue::Native(num(0));
    collect_every(&mut m, every);
    m
}

fn collect_every(m: &mut BytecodeMachine<'static>, every: u64) {
    m.heap.set_intrinsic_collect(every);
    m.heap.set_gc_stress(true);
}

/// Run `body` as the body of a built-in with no arguments.
fn run_in<R>(
    m: &mut BytecodeMachine<'static>,
    body: impl for<'f> FnOnce(&mut Cx<'f, '_>, Args) -> Result<R, ExecutionError>,
) -> Result<R, ExecutionError> {
    with_ctx(m, |ctx, view| enter(ctx, view, 0, body))
}

fn collections(m: &BytecodeMachine<'static>) -> u64 {
    m.heap.stats().collections_count
}

fn text(cx: &Cx<'_, '_>, h: Handle<'_>) -> String {
    match cx.native(h) {
        Some(PeekNative::Str(s)) => s.to_string(),
        _ => panic!("expected a string"),
    }
}

fn number(cx: &Cx<'_, '_>, h: Handle<'_>) -> i64 {
    match cx.native(h) {
        Some(PeekNative::Num(n)) => n.as_i64().unwrap(),
        _ => panic!("expected a number"),
    }
}

/// The address of the string in a slot.
fn address(cx: &Cx<'_, '_>, h: Handle<'_>) -> usize {
    match cx.native(h) {
        Some(PeekNative::Str(s)) => s.as_ptr() as usize,
        _ => panic!("expected a string"),
    }
}

/// `[10 | <thunk: [20 | <thunk: end>]>]`, evaluated to its first cell.
fn lazy_list(end: Rc<StgSyn>) -> (BytecodeMachine<'static>, AbiClosure) {
    let tail = dsl::let_(vec![dsl::thunk(end)], dsl::cons(dsl::num(20), dsl::lref(0)));
    let syn = dsl::let_(
        vec![dsl::thunk(tail)],
        dsl::cons(dsl::num(10), dsl::lref(0)),
    );
    let (prog, root, gforms) = encode(&syn, &[]);
    let mut m = bare_machine(prog, root, &gforms);
    let root = m.state.current;
    m.state.current = BcValue::Native(num(0));
    let cell = force_in(&mut m, root).unwrap();
    assert!(
        is_thunk(&field_slot(&m, &cell, 1)),
        "the tail is unevaluated"
    );
    (m, cell)
}

/// Every value a handle names survives, and is found where the collector put
/// it, when each allocation moves everything.
///
/// Fault injection: not tracing `BcMachineState::roots`, tracing it and not
/// updating it, and `alloc` not polling each fail this test.
#[test]
fn handles_follow_their_values() {
    const ITEMS: usize = 40;
    let mut m = collecting_machine(1);
    let before = collections(&m);
    run_in(&mut m, |cx, _| {
        let first = cx.alloc(|nc| nc.str("item 0"))?;
        let made_at = address(cx, first);
        let mut items = vec![first];
        for i in 1..ITEMS {
            items.push(cx.alloc(|nc| nc.str(&format!("item {i}")))?);
        }
        assert_ne!(address(cx, first), made_at, "the first string has moved");
        let list = cx.list(&items)?;
        let found = cx.elements(list)?;
        assert_eq!(found.len(), ITEMS);
        for (i, h) in found.into_iter().enumerate() {
            assert_eq!(text(cx, h), format!("item {i}"));
        }
        Ok(())
    })
    .unwrap();
    // A string each, a cell each and the end of the list; then `elements`
    // evaluates each tail.
    assert_eq!(collections(&m) - before, 3 * ITEMS as u64 + 1);
    assert!(m.state.roots.is_empty(), "the call's frame has gone");
}

/// A slot can hold a dict's list key, which has no value to stand for it.
///
/// Fault injection: `Root::scan` or `Root::scan_and_update` ignoring a `Key`
/// fails this test.
#[test]
fn key_handles_follow_their_keys() {
    let mut m = collecting_machine(1);
    run_in(&mut m, |cx, _| {
        let key = cx.root_key(|nc| {
            let view = nc.view();
            let part = DictKey::Str(view.str("part").unwrap().as_ptr());
            nc.adopt_key(DictKey::List(DictKeyList::alloc(&view, &[part]).unwrap()))
        });
        let at = |cx: &Cx<'_, '_>| match cx.peek_key(key).raw() {
            DictKey::List(list) => list.as_ptr() as usize,
            _ => panic!("expected a list key"),
        };
        let made_at = at(cx);
        for _ in 0..3 {
            cx.alloc(|nc| nc.str("other"))?;
        }
        assert_ne!(at(cx), made_at, "the key has moved");
        cx.root(|nc| {
            let raw = nc.peek_key(key).raw();
            let view = nc.view();
            let parts = raw.list_in(&view).expect("a list key");
            assert_eq!(parts.len(), 1);
            assert_eq!(parts[0].str_in(&view), Some("part"));
            nc.num(0.into())
        });
        Ok(())
    })
    .unwrap();
}

/// A nested frame lets go of all it rooted, whether or not it succeeds;
/// `scope` moves its result out first.
///
/// Fault injection: `frame` not truncating, or truncating only on success,
/// fails this test.
#[test]
fn a_frame_lets_go_of_its_roots() {
    let mut m = collecting_machine(1);
    run_in(&mut m, |cx, _| {
        cx.alloc(|nc| nc.str("outer"))?;
        let kept = cx.scope(|cx| {
            for _ in 0..5 {
                cx.alloc(|nc| nc.str("inner"))?;
            }
            cx.alloc(|nc| nc.str("kept"))
        })?;
        let failed: Result<(), _> = cx.frame(|cx| {
            cx.alloc(|nc| nc.str("inner"))?;
            Err(ExecutionError::Panic(Smid::fake(7100), "no".to_string()))
        });
        assert!(failed.is_err());
        cx.alloc(|nc| nc.str("last"))?;
        assert_eq!(text(cx, kept), "kept");
        cx.root(|nc| {
            assert_eq!(nc.machine().root_len(), 3, "outer, kept and last");
            nc.num(0.into())
        });
        Ok(())
    })
    .unwrap();
    assert!(m.state.roots.is_empty());

    let failed: Result<(), _> = run_in(&mut m, |cx, _| {
        cx.alloc(|nc| nc.str("lost"))?;
        Err(ExecutionError::Panic(Smid::fake(7101), "no".to_string()))
    });
    assert!(failed.is_err());
    assert!(m.state.roots.is_empty(), "a call that fails lets go too");
}

/// `EU_GC_INTRINSIC_COLLECT=N` collects at every `N`th point.
///
/// Fault injection: collecting at every point whatever `N` is fails this
/// test.
#[test]
fn collects_at_every_nth_point() {
    for (every, expected) in [(1, 10), (3, 3), (11, 0)] {
        let mut m = collecting_machine(every);
        let before = collections(&m);
        run_in(&mut m, |cx, _| {
            for _ in 0..10 {
                cx.alloc(|nc| nc.str("x"))?;
            }
            Ok(())
        })
        .unwrap();
        assert_eq!(collections(&m) - before, expected, "every {every}");
    }
}

/// Make `count` allocations in one builder.
fn allocate_in_one_builder(count: u64) {
    let mut m = collecting_machine(1);
    run_in(&mut m, |cx, _| {
        cx.alloc(|nc| {
            for _ in 0..count {
                DictKeyList::alloc(&nc.view(), &[])?;
            }
            Ok(nc.num(0.into()))
        })?;
        Ok(())
    })
    .unwrap();
}

#[test]
fn a_builder_may_reach_its_limit() {
    allocate_in_one_builder(BUILDER_ALLOCATIONS);
}

/// Fault injection: dropping the check in `Cx::build` fails this test.
#[test]
#[should_panic(expected = "a builder made 1025 allocations")]
fn a_builder_may_not_pass_its_limit() {
    allocate_in_one_builder(BUILDER_ALLOCATIONS + 1);
}

/// `each`, `elements` and `nth` write back the tails they evaluate, so the
/// list's next reader does not evaluate them again. For a stream that would
/// be wrong as well as slow.
///
/// Fault injection: `forced_field` reading the field and evaluating it with
/// `force` fails this test.
#[test]
fn walks_memoise_the_list() {
    type Walk = fn(&mut BytecodeMachine<'static>, AbiClosure);
    let walks: [(&str, Walk); 3] = [
        ("each", |m, cell| {
            let mut seen = Vec::new();
            let end = run_in(m, |cx, _| {
                let list = cx.root(|nc| nc.adopt(cell));
                cx.each(list, |cx, h| {
                    seen.push(number(cx, h));
                    Ok(())
                })
            });
            assert_eq!(end.unwrap(), Walked::ToEnd);
            assert_eq!(seen, [10, 20]);
        }),
        ("elements", |m, cell| {
            let seen = run_in(m, |cx, _| {
                let list = cx.root(|nc| nc.adopt(cell));
                let found = cx.elements(list)?;
                Ok(found.iter().map(|h| number(cx, *h)).collect::<Vec<_>>())
            });
            assert_eq!(seen.unwrap(), [10, 20]);
        }),
        ("nth", |m, cell| {
            run_in(m, |cx, _| {
                let list = cx.root(|nc| nc.adopt(cell));
                let second = cx.nth(list, 1)?.expect("a second element");
                assert_eq!(number(cx, second), 20);
                assert!(cx.nth(list, 2)?.is_none(), "there is no third");
                assert!(cx.nth(list, 9)?.is_none(), "nor any after");
                Ok(())
            })
            .unwrap()
        }),
    ];
    for (name, walk) in walks {
        let (mut m, cell) = lazy_list(dsl::nil());
        walk(&mut m, cell.clone());
        assert!(
            !is_thunk(&field_slot(&m, &cell, 1)),
            "{name}: the tail's slot holds the evaluated cell"
        );
    }
}

/// The walks find the same list when every step of them moves it.
#[test]
fn walks_survive_collection() {
    let (mut m, cell) = lazy_list(dsl::nil());
    collect_every(&mut m, 1);
    run_in(&mut m, |cx, _| {
        let list = cx.root(|nc| nc.adopt(cell));
        let mut seen = Vec::new();
        let along = cx.copy(list);
        let end = cx.each(along, |cx, h| {
            cx.alloc(|nc| nc.str("garbage"))?;
            seen.push(number(cx, h));
            Ok(())
        })?;
        assert_eq!((end, seen), (Walked::ToEnd, vec![10, 20]));
        let second = cx.nth(list, 1)?.expect("a second element");
        assert_eq!(number(cx, second), 20);
        assert_eq!(cx.elements(list)?.len(), 2);
        Ok(())
    })
    .unwrap();
}

/// A tail that is not a list ends `each`, for the caller to judge, and is a
/// type error to the walks that say what they want.
#[test]
fn walks_meet_an_improper_list() {
    let (mut m, cell) = lazy_list(dsl::atom(dsl::num(5)));
    run_in(&mut m, |cx, _| {
        let list = cx.root(|nc| nc.adopt(cell));
        let along = cx.copy(list);
        assert_eq!(cx.each(along, |_, _| Ok(()))?, Walked::ToNonList);
        assert_eq!(number(cx, along), 5, "the walk stops at what it met");
        assert!(cx.elements(list).is_err());
        assert!(cx.nth(list, 1)?.is_some(), "it is a list as far as that");
        assert!(cx.nth(list, 2).is_err());
        Ok(())
    })
    .unwrap();
}

/// `force_field` evaluates a field once and roots the result, collecting
/// first where the mode says so.
///
/// Fault injection: `forced_field` not polling, or reading the value before
/// it polls, fails this test.
#[test]
fn force_field_collects_and_roots() {
    let (mut m, cell) = cons_over_thunk(dsl::atom(dsl::str("head")));
    collect_every(&mut m, 1);
    let before = collections(&m);
    run_in(&mut m, |cx, _| {
        let list = cx.root(|nc| nc.adopt(cell));
        let head = cx.force_field(list, 0)?.expect("a head");
        cx.alloc(|nc| nc.str("other"))?;
        assert_eq!(text(cx, head), "head");
        assert!(
            cx.force_field(list, 2)?.is_none(),
            "there is no third field"
        );
        Ok(())
    })
    .unwrap();
    assert_eq!(collections(&m) - before, 3);
}

/// `force` evaluates what `field` read without writing it back, and collects
/// first where the mode says so.
///
/// Fault injection: `forced` not polling, or reading the value before it
/// polls, fails this test.
#[test]
fn force_collects_and_roots() {
    let (mut m, cell) = cons_over_thunk(dsl::atom(dsl::str("head")));
    collect_every(&mut m, 1);
    let before = collections(&m);
    run_in(&mut m, |cx, _| {
        let list = cx.root(|nc| nc.adopt(cell));
        let thunk = cx.field(list, 0).expect("a head");
        let head = cx.force(thunk)?;
        cx.force_into(thunk, thunk)?;
        assert_eq!(text(cx, head), "head");
        assert_eq!(text(cx, thunk), "head");
        Ok(())
    })
    .unwrap();
    assert_eq!(collections(&m) - before, 2);
}

/// An argument is read from the machine's record of the call, which a
/// collection keeps up to date.
///
/// Fault injection: not updating `BcMachineState::bif_frames` fails this
/// test.
#[test]
fn arguments_follow_their_values() {
    let mut m = collecting_machine(1);
    let root_env = m.state.root_env;
    let frame = {
        let view = MutatorHeapView::new(&m.heap);
        let held = view.str("in a slot").unwrap().as_ptr();
        let env = view
            .frame_from_saturation(
                view.array(&[BcValue::Native(Native::Str(held))]).unwrap(),
                root_env,
                Default::default(),
            )
            .unwrap();
        let constant = view.str("a constant").unwrap().as_ptr();
        BifFrame {
            env,
            args: vec![Ref::L(0), Ref::V(Native::Str(constant))],
        }
    };
    m.state.bif_frames.push(frame);
    with_ctx(&mut m, |ctx, view| {
        enter(ctx, view, 2, |cx, args| {
            assert_eq!(args.count(), 2);
            let early = cx.str(0)?.as_ptr() as usize;
            for _ in 0..3 {
                cx.alloc(|nc| nc.str("garbage"))?;
            }
            assert_eq!(cx.str(0)?, "in a slot");
            assert_eq!(cx.str(1)?, "a constant");
            assert_ne!(cx.str(0)?.as_ptr() as usize, early, "it has moved");
            let held = cx.arg(0)?;
            cx.alloc(|nc| nc.str("garbage"))?;
            assert_eq!(text(cx, held), "in a slot");
            assert!(cx.arg(2).is_err(), "there is no third argument");
            Ok(())
        })
    })
    .unwrap();
}

/// Allocate 6 MiB of strings in one call under a 1 MiB limit, keeping them
/// or not.
fn allocate_past_the_limit(keep: bool) -> (BytecodeMachine<'static>, Result<(), ExecutionError>) {
    let mut m = limited_machine();
    let text = "x".repeat(16 << 10);
    let entry = m.heap.enter_call();
    let result = run_in(&mut m, |cx, _| {
        for _ in 0..384 {
            if keep {
                cx.alloc(|nc| nc.str(&text))?;
            } else {
                cx.frame(|cx| cx.alloc(|nc| nc.str(&text)).map(|_| ()))?;
            }
        }
        Ok(())
    });
    m.heap.leave_call(entry);
    (m, result)
}

/// With no debug mode on, a call that makes garbage is collected as it runs,
/// and may make many times the heap limit of it.
///
/// Fault injection: `alloc_poll` doing nothing fails this test (the call is
/// refused its next allocation at the limit), and so does `note_alloc_poll`
/// leaving the call's own count as it was.
#[test]
fn a_call_may_make_more_garbage_than_the_limit() {
    let (m, result) = allocate_past_the_limit(false);
    result.unwrap();
    assert!(collections(&m) > 0);
}

/// A call that keeps more than the limit is stopped with the ordinary error.
#[test]
fn a_call_may_not_keep_more_than_the_limit() {
    let (_, result) = allocate_past_the_limit(true);
    assert!(
        matches!(result, Err(ExecutionError::HeapLimitExceeded(_, 1))),
        "{result:?}"
    );
}

/// The root set's own memory answers to the heap limit, and is given back
/// after a call that needed a lot of it.
///
/// Fault injection: `continuation_bytes` or `shrink_continuations` leaving
/// out the roots fails this test.
#[test]
fn the_root_set_is_counted() {
    let mut m = collecting_machine(0);
    let before = m.state.continuation_bytes();
    let count = 4 * SHRINK_STACK_BYTES / std::mem::size_of::<Root>();
    run_in(&mut m, |cx, _| {
        for _ in 0..count {
            cx.root(|nc| nc.num(0.into()));
        }
        Ok(())
    })
    .unwrap();
    assert!(m.state.continuation_bytes() >= before + 4 * SHRINK_STACK_BYTES);
    m.state.shrink_continuations();
    assert!(m.state.continuation_bytes() < before + SHRINK_STACK_BYTES);
}

//! Synthetic `StgSyn` programs, built with the STG DSL and run on the
//! bytecode machine with the runtime's globals (spec §9), each checked for its
//! exit code, its rendered output or the error it raises.

#![cfg(test)]

use std::rc::Rc;

use crate::common::sourcemap::{Smid, SourceMap};
use crate::eval::bytecode::{encode, BytecodeMachine};
use crate::eval::error::ExecutionError;
use crate::eval::stg::make_standard_runtime;
use crate::eval::stg::runtime::Runtime;
use crate::eval::stg::syntax::StgSyn;
use crate::eval::stg::testing;

/// The exit code of `syntax`.
fn run(syntax: Rc<StgSyn>) -> Option<u8> {
    run_on(testing::runtime().as_ref(), syntax)
}

/// [`run`] with the runtime given.
fn run_on(rt: &dyn Runtime, syntax: Rc<StgSyn>) -> Option<u8> {
    testing::machine(rt, syntax)
        .run(Some(1_000_000))
        .expect("bytecode run")
}

/// What `syntax` renders as YAML, with the full standard runtime (all
/// emit/render intrinsics).
fn render(syntax: Rc<StgSyn>) -> String {
    let mut source_map = SourceMap::default();
    let mut rt = make_standard_runtime(&mut source_map).expect("standard runtime");
    rt.prepare(&mut source_map);

    let mut buf: Vec<u8> = Vec::new();
    {
        let mut emitter = crate::export::create_emitter("yaml", &mut buf).expect("yaml emitter");
        emitter.stream_start().expect("buffer stream start");
        let (prog, root, gforms) = encode(&syntax, &rt.globals());
        let mut m = BytecodeMachine::new(prog, root, &gforms, rt.intrinsics(), emitter, 0, false)
            .expect("build bytecode machine");
        m.run(None).expect("bytecode run");
        m.take_emitter().stream_end().expect("buffer stream end");
    }
    String::from_utf8(buf).expect("output utf-8")
}

/// The error that `syntax` raises, out of the `Traced` that must wrap it with
/// its env and stack traces.
fn run_error(syntax: Rc<StgSyn>) -> ExecutionError {
    let rt = testing::runtime();
    let err = testing::machine(rt.as_ref(), syntax)
        .run(Some(1_000_000))
        .expect_err("the program should raise an error");
    match err {
        ExecutionError::Traced(inner, _) => *inner,
        other => panic!("the error should be Traced, got {other:?}"),
    }
}

/// Assert that `syntax` raises a `NotValue` blaming `smid` and describing what
/// it found as `context` (eu-v6c4, eu-0lvf).
fn assert_not_value(syntax: Rc<StgSyn>, smid: Smid, context: &str) {
    match run_error(syntax) {
        ExecutionError::NotValue(s, c) => assert_eq!((s, c.as_str()), (smid, context)),
        other => panic!("expected NotValue, got {other:?}"),
    }
}

mod tests {
    use super::*;

    use crate::eval::machine::intrinsic::StgIntrinsic;
    use crate::eval::stg::force::ForceWhnf;

    use crate::eval::stg::syntax::dsl;
    use crate::eval::stg::tags::DataConstructor;

    /// `case __ISLIST(value) { BoolTrue -> 1 ; BoolFalse -> 0 }`.
    fn islist_case(value: crate::eval::stg::syntax::LambdaForm) -> Rc<StgSyn> {
        let islist = crate::eval::intrinsics::bif_index_of("ISLIST");
        dsl::let_(
            vec![value],
            dsl::case(
                dsl::app_bif(islist, vec![dsl::lref(0)]),
                vec![
                    (DataConstructor::BoolTrue.tag(), dsl::atom(dsl::num(1))),
                    (DataConstructor::BoolFalse.tag(), dsl::atom(dsl::num(0))),
                ],
                dsl::atom(dsl::num(9)),
            ),
        )
    }

    #[test]
    fn lookup_failure_suggestions() {
        // A block `{ foo: 1, bar: 2 }`; look up the missing key `bax`. The
        // error names the key, suggests `bar` (edit distance 1) and lists both
        // keys. This exercises `collect_block_keys` (eu-ter9).
        let lookup_fail = crate::eval::intrinsics::bif_index_of("LOOKUP_FAIL");
        let syn = dsl::letrec_(
            vec![
                dsl::value(dsl::pair("foo", dsl::num(1))),
                dsl::value(dsl::pair("bar", dsl::num(2))),
                dsl::value(dsl::nil()),
                // [bar]
                dsl::value(dsl::cons(dsl::lref(1), dsl::lref(2))),
                // [foo, bar]
                dsl::value(dsl::cons(dsl::lref(0), dsl::lref(3))),
                // block over the kv-list
                dsl::value(dsl::block(dsl::lref(4))),
            ],
            dsl::app_bif(lookup_fail, vec![dsl::sym("bax"), dsl::lref(5)]),
        );
        match run_error(syn) {
            ExecutionError::LookupFailure(_, d) => {
                assert_eq!(d.0, "bax");
                assert_eq!(d.1, ["bar"]);
                assert_eq!(d.2, ["foo", "bar"]);
            }
            other => panic!("expected LookupFailure, got {other:?}"),
        }
    }

    #[test]
    fn arithmetic() {
        // __ADD(2, 3) -> 5
        let syn = dsl::app_bif(
            crate::eval::intrinsics::bif_index_of("ADD"),
            vec![dsl::num(2), dsl::num(3)],
        );
        assert_eq!(run(syn), Some(5));
    }

    #[test]
    fn let_binding() {
        // let x = 5 in x -> 5
        let syn = dsl::let_(vec![dsl::value(dsl::atom(dsl::num(5)))], dsl::local(0));
        assert_eq!(run(syn), Some(5));
    }

    #[test]
    fn not_value_boolean() {
        // Ann(S, __STR(true)) — passing a boolean to an intrinsic that resolves
        // its argument to a native. It must describe the boolean ("a boolean
        // (true)", not "expected a native value") and carry the enclosing
        // annotation `S` on the raised NotValue. Regresses eu-v6c4 RC2
        // (resolve_native classification).
        let str_idx = crate::eval::intrinsics::bif_index_of("STR");
        let smid = Smid::from(4242);
        let syn = dsl::letrec_(
            vec![dsl::value(dsl::data(
                DataConstructor::BoolTrue.tag(),
                vec![],
            ))],
            dsl::ann(smid, dsl::app_bif(str_idx, vec![dsl::lref(0)])),
        );
        assert_not_value(syn, smid, "a boolean (true)");
    }

    #[test]
    fn not_value_block() {
        // Ann(S, __STR({})) — passing a block where a native is expected. It
        // is classified as "a block", with the annotation `S`.
        let str_idx = crate::eval::intrinsics::bif_index_of("STR");
        let smid = Smid::from(99);
        let syn = dsl::letrec_(
            vec![
                dsl::value(dsl::nil()),               // 0: empty entry list
                dsl::value(dsl::block(dsl::lref(0))), // 1: {} block
            ],
            dsl::ann(smid, dsl::app_bif(str_idx, vec![dsl::lref(1)])),
        );
        assert_not_value(syn, smid, "a block");
    }

    #[test]
    fn case_over_nil() {
        // case nil { nil -> 7 } else 0 -> 7
        let nil_tag = crate::eval::stg::tags::DataConstructor::ListNil.tag();
        let syn = dsl::case(
            dsl::nil(),
            vec![(nil_tag, dsl::atom(dsl::num(7)))],
            dsl::atom(dsl::num(0)),
        );
        assert_eq!(run(syn), Some(7));
    }

    #[test]
    fn application() {
        // let id = \x. x in id(5) -> 5
        let syn = dsl::let_(
            vec![dsl::lambda(1, dsl::local(0))],
            dsl::app(dsl::lref(0), vec![dsl::num(5)]),
        );
        assert_eq!(run(syn), Some(5));
    }

    #[test]
    fn partial_application() {
        // letrec k = \x y. x
        //        p = k(9)
        // in p(4) -> 9   (PAP build + saturate)
        let syn = dsl::letrec_(
            vec![
                dsl::lambda(2, dsl::local(0)),
                dsl::thunk(dsl::app(dsl::lref(0), vec![dsl::num(9)])),
            ],
            dsl::app(dsl::lref(1), vec![dsl::num(4)]),
        );
        assert_eq!(run(syn), Some(9));
    }

    #[test]
    fn comparison_bool() {
        // case __LT(2, 3) { BoolTrue -> 42 ; BoolFalse -> 7 } else 0 -> 42.
        // Exercises return_bool (a constructor-template return) + case
        // dispatch on the resulting boolean data value.
        let lt = crate::eval::intrinsics::bif_index_of("LT");
        let syn = dsl::case(
            dsl::app_bif(lt, vec![dsl::num(2), dsl::num(3)]),
            vec![
                (DataConstructor::BoolTrue.tag(), dsl::atom(dsl::num(42))),
                (DataConstructor::BoolFalse.tag(), dsl::atom(dsl::num(7))),
            ],
            dsl::atom(dsl::num(0)),
        );
        assert_eq!(run(syn), Some(42));
    }

    #[test]
    fn demeta_meta_value() {
        // demeta(with_meta(99, 42), handler=[meta,body]->body, or_else=[v]->v)
        // A metadata-annotated value takes the handler branch -> body (42).
        let syn = dsl::demeta(
            dsl::with_meta(dsl::num(99), dsl::num(42)),
            dsl::local(1),
            dsl::local(0),
        );
        assert_eq!(run(syn), Some(42));
    }

    #[test]
    fn demeta_plain_value() {
        // demeta(7, handler=[meta,body]->body, or_else=[v]->v) -> 7.
        // A plain (non-Meta) value takes the or_else branch with the value.
        let syn = dsl::demeta(dsl::atom(dsl::num(7)), dsl::local(1), dsl::local(0));
        assert_eq!(run(syn), Some(7));
    }

    #[test]
    fn lookup_lit_hit() {
        // A block { k: 42 }, then a literal lookup of :k -> 42 (fast path:
        // the object is already a WHNF block).
        let syn = dsl::letrec_(
            vec![
                dsl::value(dsl::atom(dsl::num(42))),               // 0: v
                dsl::value(dsl::atom(dsl::num(7))),                // 1: w (default)
                dsl::value(dsl::pair("k", dsl::lref(0))),          // 2: BlockPair(:k, v)
                dsl::value(dsl::nil()),                            // 3: nil
                dsl::value(dsl::cons(dsl::lref(2), dsl::lref(3))), // 4: [pair]
                dsl::value(dsl::block(dsl::lref(4))),              // 5: Block([pair], 0)
            ],
            Rc::new(StgSyn::LookupLit {
                smid: Smid::default(),
                key: dsl::sym("k"),
                obj: dsl::lref(5),
                default: dsl::lref(1),
            }),
        );
        assert_eq!(run(syn), Some(42));
    }

    #[test]
    fn lookup_lit_miss() {
        // The same block, looking up an absent key -> the default (7).
        let syn = dsl::letrec_(
            vec![
                dsl::value(dsl::atom(dsl::num(42))),
                dsl::value(dsl::atom(dsl::num(7))),
                dsl::value(dsl::pair("k", dsl::lref(0))),
                dsl::value(dsl::nil()),
                dsl::value(dsl::cons(dsl::lref(2), dsl::lref(3))),
                dsl::value(dsl::block(dsl::lref(4))),
            ],
            Rc::new(StgSyn::LookupLit {
                smid: Smid::default(),
                key: dsl::sym("absent"),
                obj: dsl::lref(5),
                default: dsl::lref(1),
            }),
        );
        assert_eq!(run(syn), Some(7));
    }

    #[test]
    fn lookup_lit_slow_path() {
        // The object is an unevaluated thunk `id(block)`, not a WHNF block, so
        // LookupLit forces it (LookupLitForce continuation) before the lookup.
        let syn = dsl::letrec_(
            vec![
                dsl::value(dsl::atom(dsl::num(42))),                    // 0: v
                dsl::value(dsl::atom(dsl::num(7))),                     // 1: w
                dsl::value(dsl::pair("k", dsl::lref(0))),               // 2: pair
                dsl::value(dsl::nil()),                                 // 3: nil
                dsl::value(dsl::cons(dsl::lref(2), dsl::lref(3))),      // 4: list
                dsl::value(dsl::block(dsl::lref(4))),                   // 5: block (WHNF)
                dsl::lambda(1, dsl::local(0)),                          // 6: id
                dsl::thunk(dsl::app(dsl::lref(6), vec![dsl::lref(5)])), // 7: id(block)
            ],
            Rc::new(StgSyn::LookupLit {
                smid: Smid::default(),
                key: dsl::sym("k"),
                obj: dsl::lref(7),
                default: dsl::lref(1),
            }),
        );
        assert_eq!(run(syn), Some(42));
    }

    #[test]
    fn rendered_boxed_number() {
        // RENDER_DOC(boxed 42) — the top-level render path (RenderDoc ->
        // Render -> EMITx) emitting a YAML document.
        let render_doc = crate::eval::intrinsics::index("RENDER_DOC").expect("RENDER_DOC");
        let syn = dsl::let_(
            vec![dsl::value(dsl::data(
                DataConstructor::BoxedNumber.tag(),
                vec![dsl::num(42)],
            ))],
            dsl::app(dsl::gref(render_doc), vec![dsl::lref(0)]),
        );
        assert_eq!(render(syn), "---\n42\n");
    }

    #[test]
    fn rendered_block() {
        // RENDER_DOC({ k: 42 }) — exercises the block-rendering walker
        // (RenderKv / block start+end) plus scalar emission.
        let render_doc = crate::eval::intrinsics::index("RENDER_DOC").expect("RENDER_DOC");
        let syn = dsl::letrec_(
            vec![
                dsl::value(dsl::data(
                    DataConstructor::BoxedNumber.tag(),
                    vec![dsl::num(42)],
                )), // 0: boxed 42
                dsl::value(dsl::pair("k", dsl::lref(0))), // 1: BlockPair(:k, v)
                dsl::value(dsl::nil()),                   // 2: nil
                dsl::value(dsl::cons(dsl::lref(1), dsl::lref(2))), // 3: [pair]
                dsl::value(dsl::block(dsl::lref(3))),     // 4: block
            ],
            dsl::app(dsl::gref(render_doc), vec![dsl::lref(4)]),
        );
        assert_eq!(render(syn), "---\nk: 42\n");
    }

    #[test]
    fn dbg_repr() {
        // RENDER_DOC(DBG_REPR(boxed 42)) — the debug-repr intrinsic, migrated
        // to the neutral ABI (resolve_closure/data_tag/data_field/value_native).
        let dbg_repr = crate::eval::intrinsics::index("DBG_REPR").expect("DBG_REPR");
        let render_doc = crate::eval::intrinsics::index("RENDER_DOC").expect("RENDER_DOC");
        let syn = dsl::letrec_(
            vec![
                dsl::value(dsl::data(
                    DataConstructor::BoxedNumber.tag(),
                    vec![dsl::num(42)],
                )), // 0: boxed 42
                dsl::value(dsl::app(dsl::gref(dbg_repr), vec![dsl::lref(0)])), // 1: DBG_REPR(0)
            ],
            dsl::app(dsl::gref(render_doc), vec![dsl::lref(1)]),
        );
        assert_eq!(render(syn), "---\n\"42\"\n");
    }

    #[test]
    fn islist_true() {
        // __ISLIST(nil) -> true -> 1. Exercises the migrated list predicate
        // (resolve_closure + data_tag).
        let syn = islist_case(dsl::value(dsl::nil()));
        assert_eq!(run(syn), Some(1));
    }

    #[test]
    fn islist_false() {
        // __ISLIST(boxed 42) -> false -> 0.
        let syn = islist_case(dsl::value(dsl::data(
            DataConstructor::BoxedNumber.tag(),
            vec![dsl::num(42)],
        )));
        assert_eq!(run(syn), Some(0));
    }

    #[test]
    fn list_nth() {
        // case __LIST.NTH(1, [boxed 10, boxed 20]) { BoxedNumber(x) -> x } -> 20.
        // Exercises the migrated data_list_arg (neutral Vec<AbiClosure>) + the
        // ListNth intrinsic.

        let boxed = |n: i64| {
            dsl::value(dsl::data(
                DataConstructor::BoxedNumber.tag(),
                vec![dsl::num(n)],
            ))
        };
        let nth = crate::eval::intrinsics::bif_index_of("LIST.NTH");
        let syn = dsl::letrec_(
            vec![
                boxed(10),                                         // 0
                boxed(20),                                         // 1
                dsl::value(dsl::nil()),                            // 2
                dsl::value(dsl::cons(dsl::lref(1), dsl::lref(2))), // 3: [20]
                dsl::value(dsl::cons(dsl::lref(0), dsl::lref(3))), // 4: [10, 20]
            ],
            dsl::case(
                // Bif arg order is (list, n).
                dsl::app_bif(nth, vec![dsl::lref(4), dsl::num(1)]),
                vec![(DataConstructor::BoxedNumber.tag(), dsl::local(0))],
                dsl::atom(dsl::num(0)),
            ),
        );
        assert_eq!(run(syn), Some(20));
    }

    #[test]
    fn rendered_split_list() {
        // RENDER_DOC(__SPLIT("hi", "")) -> renders ["hi"]. Exercises the
        // migrated list builder (machine_return_strings -> return_closure_list
        // + data_value + native_value over templates) end-to-end.
        let split = crate::eval::intrinsics::bif_index_of("SPLIT");
        let render_doc = crate::eval::intrinsics::index("RENDER_DOC").expect("RENDER_DOC");
        let syn = dsl::let_(
            vec![dsl::value(dsl::app_bif(
                split,
                vec![dsl::str("hi"), dsl::str("")],
            ))],
            dsl::app(dsl::gref(render_doc), vec![dsl::lref(0)]),
        );
        assert_eq!(render(syn), "---\n- hi\n");
    }

    #[test]
    fn parse_string_json() {
        // RENDER_DOC(PARSE_STRING(:json, "{\"x\":1,\"y\":2}")) — parse a JSON
        // string to a block and render it. The parsed value is rebuilt through
        // the neutral value-construction ABI (materialise_data).
        let parse = crate::eval::intrinsics::index("PARSE_STRING").expect("PARSE_STRING");
        let render_doc = crate::eval::intrinsics::index("RENDER_DOC").expect("RENDER_DOC");
        let syn = dsl::letrec_(
            vec![
                dsl::value(dsl::box_sym("json")),
                dsl::value(dsl::box_str("{\"x\":1,\"y\":2}")),
                dsl::value(dsl::app(dsl::gref(parse), vec![dsl::lref(0), dsl::lref(1)])),
            ],
            dsl::app(dsl::gref(render_doc), vec![dsl::lref(2)]),
        );
        assert_eq!(render(syn), "---\nx: 1\ny: 2\n");
    }

    #[test]
    fn type_to_data() {
        // RENDER_DOC(TYPE_TO_DATA(s"number")) — project a type-data value to a
        // `[:t-prim :number]` tagged list, rebuilt via the neutral ABI.
        let ttd = crate::eval::intrinsics::index("TYPE_TO_DATA").expect("TYPE_TO_DATA");
        let render_doc = crate::eval::intrinsics::index("RENDER_DOC").expect("RENDER_DOC");
        let syn = dsl::letrec_(
            vec![
                dsl::value(dsl::box_type_data("number")),
                dsl::value(dsl::app(dsl::gref(ttd), vec![dsl::lref(0)])),
            ],
            dsl::app(dsl::gref(render_doc), vec![dsl::lref(1)]),
        );
        assert_eq!(render(syn), "---\n- t-prim\n- number\n");
    }

    #[test]
    fn force_whnf() {
        // let t = __ADD(1, 2) in ForceWhnf(t) -> 3
        let add = crate::eval::intrinsics::bif_index_of("ADD");
        let force = ForceWhnf.bif_index();
        let syn = dsl::let_(
            vec![dsl::thunk(dsl::app_bif(
                add,
                vec![dsl::num(1), dsl::num(2)],
            ))],
            dsl::app_bif(force, vec![dsl::lref(0)]),
        );
        assert_eq!(
            run_on(testing::runtime_with(Box::new(ForceWhnf)).as_ref(), syn),
            Some(3)
        );
    }

    #[test]
    fn deep_merge_with_fn() {
        // RENDER_DOC(MERGEWITH({k: 10}, {k: 20}, ADD)) -> {k: 30}. The colliding
        // key `:k` is combined via a lazy `ADD(ov, nv)` application thunk built
        // by the fixed-shape `apply2_thunk` primitive (App(L0,[L1,L2])).
        let mergewith = crate::eval::intrinsics::index("MERGEWITH").expect("MERGEWITH");
        let add = crate::eval::intrinsics::index("ADD").expect("ADD");
        let render_doc = crate::eval::intrinsics::index("RENDER_DOC").expect("RENDER_DOC");
        let boxed = |n: i64| {
            dsl::value(dsl::data(
                DataConstructor::BoxedNumber.tag(),
                vec![dsl::num(n)],
            ))
        };
        let syn = dsl::letrec_(
            vec![
                boxed(10),                                         // 0: boxed 10
                dsl::value(dsl::pair("k", dsl::lref(0))),          // 1: (:k, 10)
                dsl::value(dsl::nil()),                            // 2: nil
                dsl::value(dsl::cons(dsl::lref(1), dsl::lref(2))), // 3: [(:k,10)]
                dsl::value(dsl::block(dsl::lref(3))),              // 4: {k: 10}
                boxed(20),                                         // 5: boxed 20
                dsl::value(dsl::pair("k", dsl::lref(5))),          // 6: (:k, 20)
                dsl::value(dsl::cons(dsl::lref(6), dsl::lref(2))), // 7: [(:k,20)]
                dsl::value(dsl::block(dsl::lref(7))),              // 8: {k: 20}
                dsl::value(dsl::app(
                    dsl::gref(mergewith),
                    vec![dsl::lref(4), dsl::lref(8), dsl::gref(add)],
                )), // 9: MERGEWITH({k:10}, {k:20}, ADD)
            ],
            dsl::app(dsl::gref(render_doc), vec![dsl::lref(9)]),
        );
        assert_eq!(render(syn), "---\nk: 30\n");
    }

    #[test]
    fn producer_next_stream() {
        // RENDER_DOC(PRODUCER_NEXT(handle)) over a finite producer of 1,2,3. The
        // lazy cons-cell tail is an updatable thunk built by `bif_tail_thunk`
        // over the fixed `AppBif(PRODUCER_NEXT,[L0])` template; the shared-env
        // data-case path memoises it.
        use crate::eval::stg::stream::{register_producer, LazyProducer};

        struct VecProducer(std::vec::IntoIter<Rc<StgSyn>>);
        impl LazyProducer for VecProducer {
            fn next(&mut self) -> Option<Result<Rc<StgSyn>, ExecutionError>> {
                self.0.next().map(Ok)
            }

            fn is_pure(&self) -> bool {
                true // in-memory items; no external state to share across a fork
            }
        }
        let items = vec![dsl::box_num(1), dsl::box_num(2), dsl::box_num(3)].into_iter();

        let pn = crate::eval::intrinsics::index("PRODUCER_NEXT").expect("PRODUCER_NEXT");
        let render_doc = crate::eval::intrinsics::index("RENDER_DOC").expect("RENDER_DOC");
        let handle = register_producer(Box::new(VecProducer(items)));
        let syn = dsl::letrec_(
            vec![
                dsl::value(dsl::box_num(handle)), // 0: the handle
                dsl::thunk(dsl::app(dsl::gref(pn), vec![dsl::lref(0)])), // 1: PRODUCER_NEXT(h)
            ],
            dsl::app(dsl::gref(render_doc), vec![dsl::lref(1)]),
        );
        assert_eq!(render(syn), "---\n- 1\n- 2\n- 3\n");
    }
}

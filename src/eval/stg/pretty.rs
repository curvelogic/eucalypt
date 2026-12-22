//! Export pretty printed version of STG syntax.

use std::convert::TryFrom;

use pretty::{DocAllocator, DocBuilder};

use super::syntax::{LambdaForm, StgSyn};
use super::tags::DataConstructor;
use crate::common::prettify::{intersperse, ToPretty};
use crate::eval::intrinsics;

/// Format a data constructor tag as a readable name where possible.
fn tag_name(tag: u8) -> String {
    match DataConstructor::try_from(tag) {
        Ok(DataConstructor::Unit) => "Unit".to_string(),
        Ok(DataConstructor::BoolTrue) => "True".to_string(),
        Ok(DataConstructor::BoolFalse) => "False".to_string(),
        Ok(DataConstructor::BoxedNumber) => "Num".to_string(),
        Ok(DataConstructor::BoxedSymbol) => "Sym".to_string(),
        Ok(DataConstructor::BoxedString) => "Str".to_string(),
        Ok(DataConstructor::ListNil) => "Nil".to_string(),
        Ok(DataConstructor::ListCons) => "Cons".to_string(),
        Ok(DataConstructor::Block) => "Block".to_string(),
        Ok(DataConstructor::BlockPair) => "Pair".to_string(),
        Ok(DataConstructor::BlockKvList) => "KvList".to_string(),
        Ok(DataConstructor::BoxedZdt) => "Zdt".to_string(),
        Ok(DataConstructor::IoReturn) => "IoReturn".to_string(),
        Ok(DataConstructor::IoBind) => "IoBind".to_string(),
        Ok(DataConstructor::IoAction) => "IoAction".to_string(),
        Ok(DataConstructor::IoFail) => "IoFail".to_string(),
        Ok(DataConstructor::Clause) => "Clause".to_string(),
        Ok(DataConstructor::BoxedTypeData) => "TypeData".to_string(),
        Err(()) => format!("#{tag}"),
    }
}

impl ToPretty for LambdaForm {
    fn pretty<'b, D, A>(&'b self, allocator: &'b D) -> DocBuilder<'b, D, A>
    where
        D: DocAllocator<'b, A>,
        D::Doc: Clone,
        A: Clone,
    {
        match self {
            LambdaForm::Lambda { bound, body, .. } => allocator
                .text(format!("\u{03bb}{{{bound}}}"))
                .append(allocator.space())
                .append(body.pretty(allocator))
                .group(),
            LambdaForm::Thunk { body } => allocator
                .text("thunk ")
                .append(body.pretty(allocator))
                .group(),
            LambdaForm::Value { body } => body.pretty(allocator),
        }
    }
}

impl ToPretty for StgSyn {
    fn pretty<'b, D, A>(&'b self, allocator: &'b D) -> DocBuilder<'b, D, A>
    where
        D: DocAllocator<'b, A>,
        D::Doc: Clone,
        A: Clone,
    {
        match self {
            StgSyn::Atom { evaluand } => allocator.text(format!("{evaluand}")),
            StgSyn::Case {
                scrutinee,
                branches,
                fallback,
                ..
            } => {
                let scrutinee_doc = allocator
                    .text("case ")
                    .append(scrutinee.pretty(allocator))
                    .append(allocator.text(" of"));

                let mut branch_docs: Vec<_> = branches
                    .iter()
                    .map(|(t, c)| {
                        allocator
                            .text(tag_name(*t))
                            .append(allocator.text(" \u{2192} "))
                            .append(c.pretty(allocator))
                            .group()
                    })
                    .collect();
                if let Some(fb) = fallback {
                    branch_docs.push(
                        allocator
                            .text("_ \u{2192} ")
                            .append(fb.pretty(allocator))
                            .group(),
                    );
                }

                scrutinee_doc
                    .append(
                        allocator
                            .line()
                            .append(intersperse(allocator, branch_docs, allocator.line()).align())
                            .nest(2),
                    )
                    .group()
            }
            StgSyn::Cons { tag, args } => {
                let name = tag_name(*tag);
                if args.is_empty() {
                    return allocator.text(name);
                }
                let args_docs = args.iter().map(|r| allocator.text(format!("{r}")));
                allocator
                    .text(name)
                    .append(intersperse(allocator, args_docs, allocator.text(", ")).parens())
            }
            StgSyn::App { callable, args, .. } => {
                let args_docs = args.iter().map(|r| allocator.text(format!("{r}")));
                allocator
                    .text(format!("{callable}"))
                    .append(intersperse(allocator, args_docs, allocator.text(", ")).parens())
            }
            StgSyn::DirectApp { callable, args, .. } => {
                let args_docs = args.iter().map(|r| allocator.text(format!("{r}")));
                allocator
                    .text("→")
                    .append(allocator.text(format!("{callable}")))
                    .append(intersperse(allocator, args_docs, allocator.text(", ")).parens())
            }
            StgSyn::Bif { intrinsic, args } => {
                let name = intrinsics::intrinsic(*intrinsic as usize).name();
                let args_docs = args.iter().map(|r| allocator.text(format!("{r}")));
                allocator
                    .text(name)
                    .append(intersperse(allocator, args_docs, allocator.text(", ")).parens())
            }
            StgSyn::Let { bindings, body } => {
                let binding_docs = bindings.iter().enumerate().map(|(i, d)| {
                    allocator
                        .text(format!("[{i}] "))
                        .append(d.pretty(allocator))
                        .group()
                });
                allocator
                    .text("let ")
                    .append(
                        intersperse(
                            allocator,
                            binding_docs,
                            allocator.text(";").append(allocator.line()),
                        )
                        .align(),
                    )
                    .append(allocator.line())
                    .append(allocator.text("in "))
                    .append(body.pretty(allocator))
                    .group()
            }
            StgSyn::LetRec { bindings, body } => {
                let binding_docs = bindings.iter().enumerate().map(|(i, d)| {
                    allocator
                        .text(format!("[{i}] "))
                        .append(d.pretty(allocator))
                        .group()
                });
                allocator
                    .text("letrec ")
                    .append(
                        intersperse(
                            allocator,
                            binding_docs,
                            allocator.text(";").append(allocator.line()),
                        )
                        .align(),
                    )
                    .append(allocator.line())
                    .append(allocator.text("in "))
                    .append(body.pretty(allocator))
                    .group()
            }
            StgSyn::Ann { smid, body } => allocator
                .text(format!("@{smid} "))
                .append(body.pretty(allocator)),
            StgSyn::Meta { meta, body } => allocator
                .text("`")
                .append(allocator.text(format!("{meta}")))
                .append(allocator.text(" "))
                .append(allocator.text(format!("{body}"))),
            StgSyn::DeMeta {
                scrutinee,
                handler,
                or_else,
            } => {
                let scrutinee_doc = scrutinee.pretty(allocator);
                let handler_doc = allocator
                    .text("meta \u{2192} ")
                    .append(handler.pretty(allocator))
                    .group();
                let else_doc = allocator
                    .text("_ \u{2192} ")
                    .append(or_else.pretty(allocator))
                    .group();

                allocator
                    .text("demeta ")
                    .append(scrutinee_doc)
                    .append(allocator.text(" of"))
                    .append(
                        allocator
                            .line()
                            .append(handler_doc)
                            .append(allocator.line())
                            .append(else_doc)
                            .nest(2),
                    )
                    .group()
            }
            StgSyn::Seq { scrutinee, body } => allocator
                .text("seq ")
                .append(scrutinee.pretty(allocator))
                .append(allocator.text(" in "))
                .append(body.pretty(allocator))
                .group(),
            StgSyn::LookupLit {
                key, obj, default, ..
            } => allocator
                .text("lookup ")
                .append(allocator.text(format!("{obj}")))
                .append(allocator.text(" . "))
                .append(allocator.text(format!("{key}")))
                .append(allocator.text(" or "))
                .append(allocator.text(format!("{default}")))
                .group(),
            StgSyn::FusedPrimop {
                primop_id,
                left,
                right,
                inner,
            } => allocator
                .text(format!("fused[{primop_id}]({left},{right}) "))
                .append(inner.pretty(allocator))
                .group(),
            StgSyn::BlackHole => allocator.text("HOLE"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::super::syntax::dsl::*;
    use super::*;
    use crate::common::prettify::{on_small_stack, prettify};
    use crate::common::sourcemap::Smid;
    use crate::eval::stg::syntax::Ref;
    use std::rc::Rc;

    /// One test per form that can hold any number of parts: each must print
    /// and free its document without nesting once per part (eu-sll1u).
    macro_rules! small_stack_tests {
        ($($name:ident: $syn:expr;)*) => {$(
            #[test]
            fn $name() {
                on_small_stack(|| {
                    let syn: Rc<StgSyn> = $syn;
                    assert!(prettify(&*syn).len() > 80_000);
                });
            }
        )*};
    }

    fn refs() -> Vec<Ref> {
        (0..40_000).map(lref).collect()
    }

    fn values() -> Vec<LambdaForm> {
        (0..40_000).map(|i| value(local(i))).collect()
    }

    small_stack_tests! {
        long_call_on_a_small_stack: app(lref(0), refs());
        long_direct_call_on_a_small_stack: Rc::new(StgSyn::DirectApp {
            smid: Smid::default(),
            callable: lref(0),
            args: refs(),
            eager_args: false,
        });
        long_bif_on_a_small_stack: app_bif(0, refs());
        long_data_on_a_small_stack: Rc::new(StgSyn::Cons {
            tag: DataConstructor::ListCons.tag(),
            args: refs(),
        });
        long_let_on_a_small_stack: let_(values(), local(0));
        long_letrec_on_a_small_stack: letrec_(values(), local(0));
        long_case_on_a_small_stack: switch(
            local(0),
            (0..40_000).map(|i| (DataConstructor::ListCons.tag(), local(i))).collect(),
        );
    }
}

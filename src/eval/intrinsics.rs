//! The table of built-in functions, and what the compiler reads from it
use crate::common::sourcemap::Smid;
use crate::core::expr::{acore, core, RcExpr};
use crate::eval::emit::Emitter;
use crate::eval::error::ExecutionError;
use crate::eval::machine::{
    cx,
    intrinsic::{IntrinsicMachine, Rooted, StgIntrinsic},
};
use crate::eval::memory::{mutator::MutatorHeapView, syntax::Ref};
use crate::eval::stg::{
    self,
    syntax::LambdaForm,
    wrap::{wrap, wrap_prepared, Prepare},
};
use crate::eval::types::*;

pub struct Intrinsic {
    name: &'static str,
    ty: Box<IntrinsicType>,
    strict: Vec<usize>,
}

impl Intrinsic {
    pub fn new(name: &'static str, ty: Box<IntrinsicType>, strict: Vec<usize>) -> Self {
        Intrinsic { name, ty, strict }
    }

    pub fn name(&self) -> &'static str {
        self.name
    }

    pub fn arity(&self) -> usize {
        self.ty.arity().unwrap()
    }

    /// Strict argument indices for seeding the demand signature table.
    ///
    /// Only used by `analyse_demand::build_intrinsic_signatures()` to
    /// construct the demand signature table. All other callers should
    /// use `strict_indices_for(name)` from `core::analyse_demand`.
    pub(crate) fn strict_indices(&self) -> &[usize] {
        &self.strict
    }

    pub fn ty(&self) -> &IntrinsicType {
        self.ty.as_ref()
    }

    pub fn acore(&self) -> RcExpr {
        acore::bif(self.name)
    }

    pub fn core(&self, smid: Smid) -> RcExpr {
        core::bif(smid, self.name)
    }
}

/// How the body of a built-in holds what it reads out of the heap.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Body {
    /// As raw pointers, so nothing may be collected when it allocates
    /// ([`StgIntrinsic::execute`]).
    Raw,
    /// As handles the collector updates, so a collection may run whenever it
    /// allocates ([`Rooted::run`]).
    Rooted,
}

/// What the table says of the built-in an implementation is for.
///
/// The [`intrinsics!`] table implements this for each implementation it
/// lists, so one that is left out of the table does not compile.
pub trait TableRow {
    /// The position of its row, which is its global slot.
    fn index(&self) -> usize;

    /// The STG wrapper that prepares the arguments and calls it.
    fn wrapper(&self, annotation: Smid) -> LambdaForm;

    /// What the row says of its body.
    fn body(&self) -> Body;

    /// Run its body on the arguments of the innermost call.
    ///
    /// # Safety
    ///
    /// `args` must point at the arguments the machine has recorded for that
    /// call, and nothing but a collection may write to them until this
    /// returns.
    unsafe fn call(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        emitter: &mut dyn Emitter,
        args: *const [Ref],
    ) -> Result<(), ExecutionError>;
}

/// A wrapper written by hand, for a built-in the table marks `Custom`.
pub trait CustomWrapper: StgIntrinsic {
    fn custom_wrapper(&self) -> LambdaForm;
}

/// The wrapper the last column of the table asks for.
macro_rules! row_wrapper {
    ($imp:expr, $annotation:expr, Default) => {
        wrap($imp.index(), $imp.info(), $annotation)
    };
    ($imp:expr, $annotation:expr, Custom) => {
        $imp.custom_wrapper()
    };
    ($imp:expr, $annotation:expr, Steps [$($arg:literal: $prepare:ident),+]) => {
        wrap_prepared($imp, &[$(($arg, Prepare::$prepare)),+])
    };
}

/// The call to a body the table marks `Raw` or `Rooted`.
macro_rules! row_call {
    ($imp:expr, $machine:expr, $view:expr, $emitter:expr, $args:expr, Raw) => {
        // SAFETY: the caller of `TableRow::call` promises it. The slice stays
        // where it is while the body runs: a collection rewrites the pointers
        // in it, and the body reads each argument from it afresh.
        $imp.execute($machine, $view, $emitter, unsafe { &*$args })
    };
    ($imp:expr, $machine:expr, $view:expr, $emitter:expr, $args:expr, Rooted) => {
        cx::enter($machine, $view, $args.len(), |cx, args| {
            Rooted::run($imp, cx, $emitter, args)
        })
    };
}

/// Define the built-in functions, one row for each. From left to right:
///
/// - the name, which the prelude calls with `__` in front;
/// - the type, whose number of arguments is the built-in's arity;
/// - the positions of the arguments it is strict in, which demand analysis
///   starts from;
/// - the implementation, and how its body holds what it reads out of the heap
///   ([`Body`]): `Raw` for one that has an `execute`, and `Rooted` for one that
///   has a [`Rooted::run`]. Every new one is `Rooted`;
/// - how the wrapper prepares the arguments: `Default` evaluates and unboxes
///   the strict ones as their types say ([`wrap`]), `Steps` takes the steps
///   given, in that order ([`Prepare`]), and `Custom` is written by hand
///   ([`CustomWrapper`]).
///
/// Both the catalogue and the runtime's implementations come from these rows,
/// so neither can have an entry the other lacks. A row's position is its
/// global slot, which the prelude blob bakes in: add new rows at the end.
macro_rules! intrinsics {
    ($(
        $name:literal
        ($($arg:ident),*) -> $ret:ident
        [$($strict:literal),*]
        $body:ident($module:ident::$imp:ident)
        $wrapper:ident $([$($steps:tt)+])?;
    )+) => {
        lazy_static! {
            static ref INTRINSICS: Vec<Intrinsic> = vec![$(
                Intrinsic {
                    name: $name,
                    ty: function([$($arg(),)* $ret()]).unwrap(),
                    strict: vec![$($strict),*],
                },
            )+];
        }

        /// The implementation of every row, in the order of the table.
        pub(crate) fn implementations() -> Vec<Box<dyn StgIntrinsic>> {
            vec![$(Box::new(stg::$module::$imp)),+]
        }

        /// The position of each implementation's row.
        enum Position {
            $($imp),+
        }

        $(
            impl TableRow for stg::$module::$imp {
                fn index(&self) -> usize {
                    Position::$imp as usize
                }

                fn wrapper(&self, _annotation: Smid) -> LambdaForm {
                    row_wrapper!(self, _annotation, $wrapper $([$($steps)+])?)
                }

                fn body(&self) -> Body {
                    Body::$body
                }

                unsafe fn call(
                    &self,
                    machine: &mut dyn IntrinsicMachine,
                    view: MutatorHeapView<'_>,
                    emitter: &mut dyn Emitter,
                    args: *const [Ref],
                ) -> Result<(), ExecutionError> {
                    row_call!(self, machine, view, emitter, args, $body)
                }
            }
        )+
    };
}

intrinsics! {
    // allows str or sym?
    "LOOKUP"                (unk, block) -> unk                      [0, 1]        Raw(block::Lookup)                 Custom;
    // boxed sym
    "LOOKUPOR"              (unk, unk, block) -> unk                 [0, 2]        Raw(block::LookupOr)               Custom;
    "RENDER"                (any) -> unit                            [0]           Raw(render::Render)                Custom;
    "EMIT0"                 () -> unit                               []            Raw(emit::Emit0)                   Default;
    "EMITT"                 () -> unit                               []            Raw(emit::EmitT)                   Default;
    "EMITF"                 () -> unit                               []            Raw(emit::EmitF)                   Default;
    "EMITx"                 (any) -> unit                            [0]           Raw(emit::EmitNative)              Default;
    // Only the branch chosen (argument 1 or 2) is entered.
    "IF"                    (bool_, any, any) -> any                 [0]           Raw(boolean::If)                   Custom;
    "EQ"                    (any, any) -> bool_                      [0, 1]        Raw(eq::Eq)                        Custom;
    "NULL"                  () -> unit                               []            Raw(null::Null)                    Custom;
    "ADD"                   (num, num) -> num                        [0, 1]        Raw(arith::Add)                    Custom;
    "SUB"                   (num, num) -> num                        [0, 1]        Raw(arith::Sub)                    Custom;
    "MUL"                   (num, num) -> num                        [0, 1]        Raw(arith::Mul)                    Custom;
    "DIV"                   (num, num) -> num                        [0, 1]        Raw(arith::Div)                    Custom;
    "PANIC"                 (str_) -> unk                            [0]           Raw(panic::Panic)                  Default;
    "BLOCK"                 (list) -> block                          []            Raw(block::Block)                  Custom;
    // KV can take block KV or list and return block KV
    "KV"                    (unk) -> unk                             []            Raw(block::Kv)                     Custom;
    "MATCHES_KEY"           (unk, sym) -> bool_                      [0, 1]        Raw(block::MatchesKey)             Custom;
    // can take any key-value form
    "EXTRACT_VALUE"         (unk) -> unk                             [0]           Raw(block::ExtractValue)           Custom;
    "AND"                   (bool_, bool_) -> bool_                  [0]           Raw(boolean::And)                  Custom;
    "OR"                    (bool_, bool_) -> bool_                  [0]           Raw(boolean::Or)                   Custom;
    "NOT"                   (bool_) -> bool_                         [0]           Raw(boolean::Not)                  Custom;
    "TRUE"                  () -> bool_                              []            Raw(boolean::True)                 Custom;
    "FALSE"                 () -> bool_                              []            Raw(boolean::False)                Custom;
    "RENDER_ITEMS"          (any) -> unit                            [0]           Raw(render::RenderItems)           Custom;
    "RENDER_BLOCK_ITEMS"    (any) -> unit                            [0]           Raw(render::RenderBlockItems)      Custom;
    "RENDER_KV"             (any) -> unit                            [0]           Raw(render::RenderKv)              Custom;
    "EMIT["                 () -> unit                               []            Raw(emit::EmitSeqStart)            Default;
    "EMIT]"                 () -> unit                               []            Raw(emit::EmitSeqEnd)              Default;
    "EMIT{"                 () -> unit                               []            Raw(emit::EmitBlockStart)          Default;
    "EMIT}"                 () -> unit                               []            Raw(emit::EmitBlockEnd)            Default;
    "SATURATED"             (any) -> bool_                           [0]           Raw(render::Saturated)             Default;
    "RENDER_DOC"            (any) -> unit                            [0]           Raw(render::RenderDoc)             Custom;
    "EMIT<"                 () -> unit                               []            Raw(emit::EmitDocStart)            Default;
    "EMIT>"                 () -> unit                               []            Raw(emit::EmitDocEnd)              Default;
    "LOOKUPOR#"             (unk, unk, block) -> unk                 [2]           Raw(block::LookupOrUnboxed)        Custom;
    "CONS"                  (any, list) -> list                      []            Raw(list::Cons)                    Custom;
    "NIL"                   () -> list                               []            Raw(list::Nil)                     Custom;
    "HEAD"                  (list) -> unk                            [0]           Raw(list::Head)                    Custom;
    "TAIL"                  (list) -> list                           [0]           Raw(list::Tail)                    Custom;
    "MERGE"                 (record, record) -> record               []            Raw(block::Merge)                  Custom;
    "ELEMENTS"              (record) -> list                         [0]           Raw(block::Elements)               Custom;
    "META"                  (any) -> unk                             [0]           Raw(meta::Meta)                    Custom;
    "WITHMETA"              (any, any) -> unk                        []            Raw(meta::WithMeta)                Custom;
    "LT"                    (num, num) -> bool_                      [0, 1]        Raw(arith::Lt)                     Custom;
    "GT"                    (num, num) -> bool_                      [0, 1]        Raw(arith::Gt)                     Custom;
    "LTE"                   (num, num) -> bool_                      [0, 1]        Raw(arith::Lte)                    Custom;
    "GTE"                   (num, num) -> bool_                      [0, 1]        Raw(arith::Gte)                    Custom;
    "MOD"                   (num, num) -> num                        [0, 1]        Raw(arith::Mod)                    Default;
    "FLOOR"                 (num) -> num                             [0]           Raw(arith::Floor)                  Default;
    "CEILING"               (num) -> num                             [0]           Raw(arith::Ceil)                   Default;
    "STR"                   (any) -> str_                            [0]           Raw(string::Str)                   Custom;
    "SPLIT"                 (str_, str_) -> list                     [0, 1]        Raw(string::Split)                 Default;
    "MATCH"                 (str_, str_) -> list                     [0, 1]        Raw(string::Match)                 Default;
    "MATCHES"               (str_, str_) -> list                     [0, 1]        Raw(string::Matches)               Default;
    "JOIN"                  (list, str_) -> str_                     [0, 1]        Raw(string::Join)                  Custom;
    "LETTERS"               (str_) -> list                           [0]           Raw(string::Letters)               Default;
    "FMT"                   (any, str_) -> str_                      [0, 1]        Raw(string::Fmt)                   Custom;
    "UPPER"                 (str_) -> str_                           [0]           Raw(string::Upper)                 Default;
    "LOWER"                 (str_) -> str_                           [0]           Raw(string::Lower)                 Default;
    "SYM"                   (str_) -> sym                            [0]           Raw(string::Sym)                   Default;
    "seqStrList"            (list) -> list                           [0]           Raw(force::SeqStrList)             Custom;
    "DEKV"                  (unk) -> list                            [0]           Raw(block::Dekv)                   Custom;
    // can take any key-value form
    "EXTRACT_KEY"           (unk) -> sym                             [0]           Raw(block::ExtractKey)             Custom;
    // can take any key-value form
    "PACK_PAIR"             (unk) -> unk                             [0]           Raw(block::PackPair)               Custom;
    // can take any key-value form
    "BLOCK_PAIR"            (unk) -> unk                             [0]           Raw(block::BlockPair)              Custom;
    "MERGEWITH"             (record, record, unk) -> record          [0, 1]        Raw(block::MergeWith)              Custom;
    "DEEPMERGE"             (any, any) -> unk                        [0, 1]        Raw(block::DeepMerge)              Custom;
    "NUMPARSE"              (str_) -> num                            [0]           Raw(string::NumParse)              Default;
    "ZDT"                   (num, num, num, num, num, num, str_) -> zdt [0, 1, 2, 3, 4, 5, 6] Raw(time::Zdt)                     Default;
    "ZDT.FROM_EPOCH"        (num) -> zdt                             [0]           Raw(time::ZdtFromEpoch)            Default;
    "ZDT.FIELDS"            (zdt) -> unk                             [0]           Raw(time::ZdtFields)               Default;
    "IFIELDS"               (num) -> unk                             [0]           Raw(time::ZdtIFields)              Custom;
    "ZDT.PARSE"             (str_) -> zdt                            [0]           Raw(time::ZdtParse8601)            Default;
    "ZDT.FORMAT"            (zdt) -> str_                            [0]           Raw(time::ZdtFormat8601)           Default;
    "SUPPRESSES"            (record) -> bool_                        [0]           Raw(render::Suppresses)            Custom;
    "K[]"                   () -> list                               []            Raw(constant::KEmptyList)          Custom;
    "K{}"                   () -> record                             []            Raw(constant::KEmptyBlock)         Custom;
    "DQ"                    () -> str_                               []            Raw(string::Dq)                    Custom;
    "EMITTAGx"              (str_, any) -> unk                       [0, 1]        Raw(emit::EmitTagNative)           Default;
    "EMITTAG["              (str_) -> unk                            [0]           Raw(emit::EmitTagSeqStart)         Default;
    "EMITTAG{"              (str_) -> unk                            [0]           Raw(emit::EmitTagBlockStart)       Default;
    "TAG"                   (record) -> str_                         [0]           Raw(render::Tag)                   Custom;
    "REQUIRES"              (str_) -> unit                           [0]           Raw(version::Requires)             Default;
    "BASE64_ENCODE"         (str_) -> str_                           [0]           Raw(encoding::Base64Encode)        Default;
    "BASE64_DECODE"         (str_) -> str_                           [0]           Raw(encoding::Base64Decode)        Default;
    "SHA256"                (str_) -> str_                           [0]           Raw(encoding::Sha256Hash)          Default;
    "SET.EMPTY"             () -> unk                                []            Raw(set::SetEmpty)                 Default;
    "SET.OF"                (list) -> unk                            [0]           Raw(set::SetOf)                    Steps[0: Key];
    "SET.TO_LIST"           (unk) -> list                            [0]           Raw(set::SetToList)                Default;
    "SET.ADD"               (unk, any) -> unk                        [0, 1]        Raw(set::SetAdd)                   Steps[1: Whnf, 0: Key];
    "SET.REMOVE"            (unk, any) -> unk                        [0, 1]        Raw(set::SetRemove)                Steps[1: Whnf, 0: Key];
    "SET.CONTAINS"          (unk, any) -> bool_                      [0, 1]        Raw(set::SetContains)              Steps[1: Whnf, 0: Key];
    "SET.SIZE"              (unk) -> num                             [0]           Raw(set::SetSize)                  Default;
    "SET.UNION"             (unk, unk) -> unk                        [0, 1]        Raw(set::SetUnion)                 Default;
    "SET.INTERSECT"         (unk, unk) -> unk                        [0, 1]        Raw(set::SetIntersect)             Default;
    "SET.DIFF"              (unk, unk) -> unk                        [0, 1]        Raw(set::SetDiff)                  Default;
    "ISBLOCK"               (any) -> bool_                           [0]           Raw(block::IsBlock)                Default;
    "ISLIST"                (any) -> bool_                           [0]           Raw(list::IsList)                  Default;
    "RAWMETA"               (any) -> unk                             [0]           Raw(meta::RawMeta)                 Custom;
    "PRODUCER_NEXT"         (num) -> unk                             [0]           Raw(stream_intrinsic::ProducerNext) Default;
    "LOOKUP_FAIL"           (sym, block) -> unk                      [0, 1]        Raw(block::LookupFail)             Custom;
    "POW"                   (num, num) -> num                        [0, 1]        Raw(arith::Pow)                    Default;
    "PDIV"                  (num, num) -> num                        [0, 1]        Raw(arith::PreciseDiv)             Default;
    "QUOT"                  (num, num) -> num                        [0, 1]        Raw(arith::Quot)                   Default;
    "REM"                   (num, num) -> num                        [0, 1]        Raw(arith::Rem)                    Default;
    "seqNumList"            (list) -> list                           [0]           Raw(force::SeqNumList)             Custom;
    "SORT_NUM_LIST"         (list) -> list                           [0]           Raw(list::SortNumList)             Steps[0: NumList];
    "GRAPH_UNION_FIND"      (list, num) -> list                      []            Raw(graph::GraphUnionFind)         Steps[0: NumList, 1: NumList];
    "GRAPH_TOPO_SORT"       (list, num) -> list                      []            Raw(graph::GraphTopoSort)          Steps[0: NumList, 1: NumList];
    "GRAPH_KRUSKAL_EDGES"   (list, num) -> list                      []            Raw(graph::GraphKruskalEdges)      Steps[0: NumList, 1: NumList];
    "RUNNING_MAX"           (list) -> list                           []            Raw(running::RunningMax)           Steps[0: NumList];
    "RUNNING_MIN"           (list) -> list                           []            Raw(running::RunningMin)           Steps[0: NumList];
    "RUNNING_SUM"           (list) -> list                           []            Raw(running::RunningSum)           Steps[0: NumList];
    "BITAND"                (num, num) -> num                        [0, 1]        Raw(arith::BitAnd)                 Default;
    "BITOR"                 (num, num) -> num                        [0, 1]        Raw(arith::BitOr)                  Default;
    "BITXOR"                (num, num) -> num                        [0, 1]        Raw(arith::BitXor)                 Default;
    "BITNOT"                (num) -> num                             [0]           Raw(arith::BitNot)                 Default;
    "SHL"                   (num, num) -> num                        [0, 1]        Raw(arith::Shl)                    Default;
    "SHR"                   (num, num) -> num                        [0, 1]        Raw(arith::Shr)                    Default;
    "POPCOUNT"              (num) -> num                             [0]           Raw(arith::PopCount)               Default;
    "CTZ"                   (num) -> num                             [0]           Raw(arith::Ctz)                    Default;
    "CLZ"                   (num) -> num                             [0]           Raw(arith::Clz)                    Default;
    "LIST.NTH"              (list, num) -> unk                       [0, 1]        Raw(list::ListNth)                 Default;
    "LIST.DROP"             (num, list) -> list                      [0, 1]        Raw(list::ListDrop)                Default;
    "ARRAY.ZEROS"           (list) -> unk                            [0]           Raw(array::ArrayZeros)             Steps[0: NumList];
    "ARRAY.FILL"            (list, num) -> unk                       [0, 1]        Raw(array::ArrayFill)              Steps[0: NumList, 1: Number];
    "ARRAY.FROM_FLAT"       (list, list) -> unk                      [0, 1]        Raw(array::ArrayFromFlat)          Steps[0: NumList, 1: NumList];
    "ARRAY.GET"             (unk, list) -> num                       [0, 1]        Raw(array::ArrayGet)               Steps[0: NumList, 1: Whnf];
    "ARRAY.SET"             (unk, list, num) -> unk                  [0, 1, 2]     Raw(array::ArraySet)               Steps[0: NumList, 1: Number, 2: Whnf];
    "ARRAY.SHAPE"           (unk) -> list                            [0]           Raw(array::ArrayShape)             Default;
    "ARRAY.RANK"            (unk) -> num                             [0]           Raw(array::ArrayRank)              Default;
    "ARRAY.LENGTH"          (unk) -> num                             [0]           Raw(array::ArrayLength)            Default;
    "ARRAY.TO_LIST"         (unk) -> list                            [0]           Raw(array::ArrayToList)            Default;
    "ARRAY.ISARRAY"         (unk) -> bool_                           [0]           Raw(array::ArrayIsArray)           Default;
    "ARRAY.TRANSPOSE"       (unk) -> unk                             [0]           Raw(array::ArrayTranspose)         Default;
    "ARRAY.RESHAPE"         (unk, list) -> unk                       [0, 1]        Raw(array::ArrayReshape)           Steps[0: NumList, 1: Whnf];
    "ARRAY.SLICE"           (unk, num, num) -> unk                   [0, 1, 2]     Raw(array::ArraySlice)             Default;
    "ARRAY.ADD"             (unk, unk) -> unk                        [0, 1]        Raw(array::ArrayAdd)               Default;
    "ARRAY.SUB"             (unk, unk) -> unk                        [0, 1]        Raw(array::ArraySub)               Default;
    "ARRAY.MUL"             (unk, unk) -> unk                        [0, 1]        Raw(array::ArrayMul)               Default;
    "ARRAY.DIV"             (unk, unk) -> unk                        [0, 1]        Raw(array::ArrayDiv)               Default;
    "ARRAY_INDICES"         (unk) -> list                            [0]           Raw(array::ArrayIndices)           Default;
    "ARRAY_NEIGHBOURS"      (list, list, num, unk) -> list           [0, 1, 2, 3]  Raw(array::ArrayNeighbours)        Steps[0: NumList, 1: NumList, 2: Number, 3: Whnf];
    "IO_RETURN"             (unk, unk) -> unk                        []            Raw(io::IoReturn)                  Custom;
    "IO_BIND"               (unk, unk, unk) -> unk                   []            Raw(io::IoBind)                    Custom;
    "IO_ACTION"             (unk, unk) -> unk                        []            Raw(io::IoAction)                  Custom;
    "RENDER_TO_STRING"      (any, sym) -> str_                       [0, 1]        Raw(render_to_string::RenderToString) Default;
    "PARSE_STRING"          (sym, str_) -> any                       [0, 1]        Raw(parse_string::ParseString)     Default;
    "STR_REPLACE"           (str_, str_, str_) -> str_               [0, 1, 2]     Raw(string::Replace)               Default;
    "STR_CONTAINS"          (str_, str_) -> unk                      [0, 1]        Raw(string::Contains)              Default;
    "STR_TRIM"              (str_) -> str_                           [0]           Raw(string::Trim)                  Default;
    "DBG_REPR"              (unk) -> str_                            [0]           Raw(debug::DbgRepr)                Default;
    "EXPECT"                (unk, str_, bool_, unk) -> unk           [0, 1, 2]     Raw(expect::Expect)                Default;
    "DBG"                   (str_, str_, unk) -> unk                 [0, 1, 2]     Raw(debug::Dbg)                    Default;
    "ISNUMBER"              (any) -> bool_                           [0]           Raw(list::IsNumber)                Default;
    "ISSTRING"              (any) -> bool_                           [0]           Raw(list::IsString)                Default;
    "ISSYMBOL"              (any) -> bool_                           [0]           Raw(list::IsSymbol)                Default;
    "ISBOOL"                (any) -> bool_                           [0]           Raw(list::IsBool)                  Default;
    "ISTYPEDATA"            (any) -> bool_                           [0]           Raw(list::IsTypeData)              Default;
    "VEC.OF"                (list) -> unk                            [0]           Raw(vec::VecOf)                    Steps[0: List];
    "VEC.LEN"               (unk) -> num                             [0]           Raw(vec::VecLen)                   Default;
    "VEC.NTH"               (num, unk) -> unk                        [0, 1]        Raw(vec::VecNth)                   Default;
    "VEC.SLICE"             (num, num, unk) -> unk                   [0, 1, 2]     Raw(vec::VecSlice)                 Default;
    "VEC.SAMPLE"            (list, unk) -> unk                       [0, 1]        Raw(vec::VecSample)                Steps[1: Whnf, 0: NumList];
    "VEC.SHUFFLE"           (list, unk) -> unk                       [0, 1]        Raw(vec::VecShuffle)               Steps[1: Whnf, 0: NumList];
    "VEC.TO_LIST"           (unk) -> list                            [0]           Raw(vec::VecToList)                Default;
    "OS"                    () -> str_                               []            Raw(platform::Os)                  Custom;
    "ARCH"                  () -> str_                               []            Raw(platform::Arch)                Custom;
    "SET.SAMPLE"            (list, unk) -> unk                       [0, 1]        Raw(set::SetSample)                Steps[1: Whnf, 0: NumList];
    "seqList"               (list) -> list                           [0]           Raw(force::SeqList)                Custom;
    "SAFE_LOOKUP"           (any, any) -> any                        [0, 1]        Raw(block::SafeLookup)             Custom;
    "STREAM_NEW"            (num) -> unk                             [0]           Raw(stream_prng::StreamNew)        Default;
    "STREAM_VALUE"          (unk) -> num                             [0]           Raw(stream_prng::StreamValue)      Default;
    "STREAM_ADVANCE"        (unk) -> unk                             [0]           Raw(stream_prng::StreamAdvance)    Default;
    "STREAM_FLOAT"          (unk) -> list                            [0]           Raw(stream_prng::StreamFloat)      Default;
    "STREAM_INT"            (num, unk) -> list                       [0, 1]        Raw(stream_prng::StreamInt)        Default;
    "STREAM_SPLIT"          (unk) -> list                            [0]           Raw(stream_prng::StreamSplit)      Default;
    "HEAD_EMPTY_ERR"        () -> unk                                []            Raw(list::HeadEmptyErr)            Default;
    "TAIL_EMPTY_ERR"        () -> unk                                []            Raw(list::TailEmptyErr)            Default;
    "COND"                  (list) -> any                            []            Raw(boolean::Cond)                 Custom;
    "CLAUSE"                (any, any) -> any                        []            Raw(boolean::Clause)               Custom;
    "NILP"                  (any) -> bool_                           [0]           Raw(list::NilP)                    Custom;
    // name_str -> args_list -> strict_bool -> body -> body
    "TRACE_ENTRY"           (str_, list, bool_, unk) -> unk          [0, 1, 2]     Raw(debug::TraceEntry)             Default;
    // name_str -> value -> strict_bool -> value
    // The value (argument 1) is not strict: it stays lazy so that peek mode works.
    "TRACE_EXIT"            (str_, unk, bool_) -> unk                [0, 2]        Raw(debug::TraceExit)              Default;
    "TYPE_TO_DATA"          (any) -> any                             [0]           Raw(typedata::TypeToData)          Default;
    "TYPE_FROM_STRING"      (str_) -> any                            [0]           Raw(typedata::TypeFromString)      Default;
    "ISZDT"                 (any) -> bool_                           [0]           Raw(list::IsZdt)                   Default;
    "CONTRACT_FAIL"         (str_, list) -> unk                      [0, 1]        Raw(contract::ContractFail)        Custom;
    // par-map: sym -> (a -> b) -> [a] -> [b]. The leading symbol names the
    // surface combinator (`:par-map`, `:par-sum`, ...) so a boundary error
    // reports the one the user actually wrote — the reductions are prelude
    // wrappers over this same primitive. Args 0 (the name) and 2 (xs) are
    // strict, so the wrapper forces the name and the spine head before the
    // parallel driver runs.
    "PARMAP"                (sym, any, list) -> list                 [0, 2]        Rooted(parallel::ParMap)           Custom;
    // Spine-only forcing sibling of seqList: walks a list to its end via
    // the compile-time force DSL, without touching/unboxing element heads
    // and without rebuilding. Used by PARMAP's own wrapper to force xs's
    // spine ahead of the parallel driver.
    "seqSpine"              (list) -> list                           [0]           Raw(force::SeqSpine)               Custom;
    "seqKey"                (any) -> any                             [0]           Raw(force::SeqKey)                 Custom;
    "seqDictPairs"          (list) -> list                           [0]           Raw(force::SeqDictPairs)           Custom;
    "DICT.OF"               (list) -> dict_type                      [0]           Raw(dict::DictOf)                  Steps[0: DictPairs];
    "DICT.TO_LIST"          (dict_type) -> list                      [0]           Raw(dict::DictToList)              Default;
    "DICT.GET"              (any, dict_type) -> any                  [0, 1]        Raw(dict::DictGet)                 Steps[0: Key, 1: Whnf];
    "DICT.GET_OR"           (any, any, dict_type) -> any             [0, 2]        Raw(dict::DictGetOr)               Steps[0: Key, 2: Whnf];
    "DICT.ASSOC"            (any, any, dict_type) -> dict_type       [0, 2]        Raw(dict::DictAssoc)               Steps[0: Key, 2: Whnf];
    "DICT.DISSOC"           (any, dict_type) -> dict_type            [0, 1]        Raw(dict::DictDissoc)              Steps[0: Key, 1: Whnf];
    "DICT.CONTAINS"         (any, dict_type) -> bool_                [0, 1]        Raw(dict::DictContains)            Steps[0: Key, 1: Whnf];
    "DICT.SIZE"             (dict_type) -> num                       [0]           Raw(dict::DictSize)                Default;
    "DICT.KEYS"             (dict_type) -> list                      [0]           Raw(dict::DictKeys)                Steps[0: Whnf];
    "DICT.VALUES"           (dict_type) -> list                      [0]           Raw(dict::DictValues)              Steps[0: Whnf];
    "DICT.MIN"              (dict_type) -> list                      [0]           Raw(dict::DictMin)                 Steps[0: Whnf];
    "DICT.MAX"              (dict_type) -> list                      [0]           Raw(dict::DictMax)                 Steps[0: Whnf];
    "DICT.POP_MIN"          (dict_type) -> list                      [0]           Raw(dict::DictPopMin)              Steps[0: Whnf];
    "DICT.POP_MAX"          (dict_type) -> list                      [0]           Raw(dict::DictPopMax)              Steps[0: Whnf];
    "DICT.RANGE"            (any, any, dict_type) -> dict_type       [0, 1, 2]     Raw(dict::DictRange)               Steps[0: Key, 1: Key, 2: Whnf];
    "DICT.UPDATE"           (any, any, any, dict_type) -> dict_type  [0, 3]        Raw(dict::DictUpdate)              Steps[0: Key, 3: Whnf];
    "DICT.UPDATE_STRICT"    (any, any, any, dict_type) -> dict_type  [0, 3]        Raw(dict::DictUpdateStrict)        Custom;
    "DICT.MERGE_WITH"       (any, dict_type, dict_type) -> dict_type [1, 2]        Raw(dict::DictMergeWith)           Steps[1: Whnf, 2: Whnf];
    "DICT.TO_BLOCK"         (dict_type) -> block                     [0]           Raw(dict::DictToBlock)             Custom;
    "DICT.RENDER_VIEW"      (any) -> any                             [0]           Raw(dict::DictRenderView)          Default;
    "MULMOD"                (num, num, num) -> num                   [0, 1, 2]     Raw(arith::MulMod)                 Default;
    "POWMOD"                (num, num, num) -> num                   [0, 1, 2]     Raw(arith::PowMod)                 Default;
    "MODINV"                (num, num) -> num                        [0, 1]        Raw(arith::ModInv)                 Default;
    "MD5"                   (str_) -> str_                           [0]           Raw(encoding::Md5Hash)             Default;
    "CODE_POINTS"           (str_) -> list                           [0]           Raw(string::CodePoints)            Default;
    "FROM_CODE_POINTS"      (list) -> str_                           [0]           Raw(string::FromCodePoints)        Custom;
    "CODE_POINT"            (str_) -> num                            [0]           Raw(string::CodePoint)             Default;
    "OF_CODE_POINT"         (num) -> str_                            [0]           Raw(string::OfCodePoint)           Default;
    // SEQ(a, b): force `a` to weak head normal form, return `b`. Strict in
    // arg 0 only; `b` is entered in tail position, so it is demanded
    // lazily-once (see analyse_demand).
    "SEQ"                   (any, any) -> any                        [0]           Raw(force::Seq)                    Custom;
    // MATCHES_WITH(s, re): all matches of `re` in `s` in one pass, each as
    // [whole, g1, ...].
    "MATCHES_WITH"          (str_, str_) -> list                     [0, 1]        Raw(string::MatchesWith)           Default;
    // DICT.MERGE_WITH_STRICT(f, a, b): as DICT.MERGE_WITH, with each
    // combined value evaluated before the dict is returned.
    "DICT.MERGE_WITH_STRICT" (any, dict_type, dict_type) -> dict_type [1, 2]        Raw(dict::DictMergeWithStrict)     Custom;
    // seqListThen(xs, r): force each element of xs, then return r.
    "seqListThen"           (list, any) -> any                       [0]           Raw(force::SeqListThen)            Custom;
    "LN"                    (num) -> num                             [0]           Raw(arith::Ln)                     Default;
    "LOG2"                  (num) -> num                             [0]           Raw(arith::Log2)                   Default;
    "LOG10"                 (num) -> num                             [0]           Raw(arith::Log10)                  Default;
    "EXP"                   (num) -> num                             [0]           Raw(arith::Exp)                    Default;
    "SQRT"                  (num) -> num                             [0]           Raw(arith::Sqrt)                   Default;
    // ILOG(b, n): exact integer floor logarithm.
    "ILOG"                  (num, num) -> num                        [0, 1]        Raw(arith::ILog)                   Default;
    // MERGE_FAST(lcons, rcons): internal fast path tried first by MERGE's
    // wrapper (eu-5ehp6). Returns the merged entry list when both entry
    // lists can be read without forcing anything, or Unit to send MERGE
    // down its ordinary path. Never forces its arguments.
    "MERGE_FAST"            (list, list) -> unk                      []            Raw(block::MergeFast)              Default;
    "SET.MIN"               (unk) -> unk                             [0]           Raw(set::SetMin)                   Default;
    "SET.MAX"               (unk) -> unk                             [0]           Raw(set::SetMax)                   Default;
    "SET.POP_MIN"           (unk) -> list                            [0]           Raw(set::SetPopMin)                Default;
    "SET.POP_MAX"           (unk) -> list                            [0]           Raw(set::SetPopMax)                Default;
    "ARRAY.OF"              (unk) -> unk                             [0]           Raw(array::ArrayOf)                Steps[0: Key];
    "ARRAY.PUT"             (num, num, unk, unk) -> unk              [0, 1, 2, 3]  Raw(array::ArrayPut)               Default;
    "ARRAY.SWAP"            (num, num, num, unk) -> unk              [0, 1, 2, 3]  Raw(array::ArraySwap)              Default;
    "ARRAY.DIM"             (num, unk) -> num                        [0, 1]        Raw(array::ArrayDim)               Default;
    "ARRAY.UNSTACK"         (num, unk) -> list                       [0, 1]        Raw(array::ArrayUnstack)           Default;
    "ARRAY.STACK"           (num, list) -> unk                       [0, 1]        Raw(array::ArrayStack)             Custom;
    "ARRAY.CONCAT"          (num, list) -> unk                       [0, 1]        Raw(array::ArrayConcat)            Custom;
    "ARRAY.EYE"             (num) -> unk                             [0]           Raw(array::ArrayEye)               Default;
    // ROUND(x): nearest integer, halves away from zero.
    "ROUND"                 (num) -> num                             [0]           Raw(arith::Round)                  Default;
    // TRUNC(x): integer part, truncating towards zero.
    "TRUNC"                 (num) -> num                             [0]           Raw(arith::Trunc)                  Default;
    "ARRAY.SUM"             (num, unk) -> unk                        [0, 1]        Raw(array::ArraySum)               Default;
    "ARRAY.MAX"             (num, unk) -> unk                        [0, 1]        Raw(array::ArrayMax)               Default;
    "ARRAY.MIN"             (num, unk) -> unk                        [0, 1]        Raw(array::ArrayMin)               Default;
    "ARRAY.ARGMAX"          (num, unk) -> unk                        [0, 1]        Raw(array::ArrayArgMax)            Default;
    "ARRAY.ARGMIN"          (num, unk) -> unk                        [0, 1]        Raw(array::ArrayArgMin)            Default;
    "ARRAY.ABS"             (unk) -> unk                             [0]           Raw(array::ArrayAbs)               Default;
    "ARRAY.NEG"             (unk) -> unk                             [0]           Raw(array::ArrayNeg)               Default;
    "ARRAY.DOT"             (unk, unk) -> unk                        [0, 1]        Raw(array::ArrayDot)               Default;
    "ARRAY.MATMUL"          (unk, unk) -> unk                        [0, 1]        Raw(array::ArrayMatmul)            Default;
    "ARRAY.CLOSE"           (num, unk, unk) -> bool_                 [0, 1, 2]     Raw(array::ArrayClose)             Default;
    // DISTINCT_ENTRIES(packed): internal, for BLOCK's wrapper. The entries
    // of a list packed with their keys, the later of any two with the same
    // key.
    "DISTINCT_ENTRIES"      (list) -> list                           []            Raw(block::DistinctEntries)        Default;
    "RENDER_OMIT"           (any, any) -> unit                       []            Raw(render::RenderOmit)            Custom;
    "MAY_SUPPRESS"          (any) -> bool_                           []            Raw(render::MaySuppress)           Default;
    "WITHOUTMETA"           (any) -> any                             [0]           Raw(meta::WithoutMeta)             Custom;
    // EXPECT_ERROR(value, text): the value is evaluated by the body.
    "EXPECT_ERROR"          (unk, str_) -> unk                       [1]           Rooted(expect::ExpectError)        Default;
}

/// Find the index of the intrinsic with the specified name
pub fn index(name: &str) -> Option<usize> {
    INTRINSICS.iter().position(|i| i.name == name)
}

/// The type an intrinsic's catalogue index has wherever it is stored or
/// encoded: `StgSyn::Bif` / `StgSyn::FusedPrimop`, the bytecode `Bif` and
/// `FusedPrimop` operands, and the prelude blob. Widened from `u8` once the
/// catalogue approached 256 entries (eu-4verz).
pub type IntrinsicIndex = u16;

/// The number of catalogue entries an [`IntrinsicIndex`] can address.
pub const INTRINSIC_INDEX_LIMIT: usize = IntrinsicIndex::MAX as usize + 1;

/// Check that a catalogue of `count` intrinsics fits [`IntrinsicIndex`].
///
/// Building the standard runtime (`make_standard_runtime`) runs this on the
/// catalogue's length before it builds a single wrapper, so an oversize
/// catalogue is reported as an error rather than reaching the conversion in
/// [`bif_index`].
pub(crate) fn check_catalogue_size(count: usize) -> Result<(), ExecutionError> {
    if count > INTRINSIC_INDEX_LIMIT {
        Err(ExecutionError::IntrinsicCatalogueTooLarge(
            count,
            INTRINSIC_INDEX_LIMIT,
        ))
    } else {
        Ok(())
    }
}

/// Convert a catalogue position to an [`IntrinsicIndex`].
///
/// Every position below `catalogue().len()` converts once
/// [`check_catalogue_size`] has passed for the catalogue, which
/// `make_standard_runtime` makes the first step of building a runtime.
pub fn bif_index(position: usize) -> IntrinsicIndex {
    IntrinsicIndex::try_from(position).unwrap_or_else(|_| {
        unreachable!(
            "intrinsic position {position} exceeds the index type; \
             the runtime build rejects such a catalogue first"
        )
    })
}

/// The [`IntrinsicIndex`] of the named intrinsic.
pub fn bif_index_of(name: &str) -> IntrinsicIndex {
    bif_index(index(name).unwrap())
}

/// Find the catalogue entry for the intrinsic at the given index
pub fn intrinsic(index: usize) -> &'static Intrinsic {
    &INTRINSICS[index]
}

/// Names of the strict binary primops whose `binary_wrapper`-compiled
/// force-dispatch body is fusible into a single `Op::FusedPrimop`
/// superinstruction (eu-9mvh). Shared by the bytecode encoder (global-form
/// and inline-site fusion) and the STG compiler (inline-site interception)
/// so the two whitelists can never drift out of step.
pub const FUSIBLE_PRIMOP_NAMES: [&str; 8] = ["ADD", "SUB", "MUL", "DIV", "GT", "GTE", "LT", "LTE"];

/// Whether the intrinsic at `idx` is a fusible strict binary primop. Resolved
/// against [`FUSIBLE_PRIMOP_NAMES`] via the catalogue, never a hardcoded index.
pub fn is_fusible_primop_index(idx: usize) -> bool {
    FUSIBLE_PRIMOP_NAMES.iter().any(|n| index(n) == Some(idx))
}

/// Retrieve the whole ordered catalogue of intrinsics
pub fn catalogue() -> &'static [Intrinsic] {
    &INTRINSICS
}

#[cfg(test)]
mod tests {
    use super::*;

    /// eu-4verz: fails when the catalogue outgrows [`IntrinsicIndex`], the
    /// type every `Bif` and `FusedPrimop` stores its index in. Widen the type
    /// (and bump the blob wire-format version) when it does.
    ///
    /// Fault injection: lowering [`INTRINSIC_INDEX_LIMIT`] below the
    /// catalogue's size fails this test.
    #[test]
    fn catalogue_fits_the_intrinsic_index() {
        assert!(
            catalogue().len() <= INTRINSIC_INDEX_LIMIT,
            "{} intrinsics, but an IntrinsicIndex addresses only {}",
            catalogue().len(),
            INTRINSIC_INDEX_LIMIT
        );
        assert!(check_catalogue_size(catalogue().len()).is_ok());
        for (position, intrinsic) in catalogue().iter().enumerate() {
            assert_eq!(bif_index(position) as usize, position);
            assert_eq!(bif_index_of(intrinsic.name()) as usize, position);
        }
    }

    /// The limit is the size of the index type, and passing it is an error,
    /// not a panic.
    ///
    /// Fault injection: making `check_catalogue_size` accept every count, or
    /// reject a catalogue of exactly the limit, fails this test.
    #[test]
    fn an_oversize_catalogue_is_an_error() {
        assert_eq!(INTRINSIC_INDEX_LIMIT, 1 << IntrinsicIndex::BITS);
        assert!(check_catalogue_size(INTRINSIC_INDEX_LIMIT).is_ok());
        match check_catalogue_size(INTRINSIC_INDEX_LIMIT + 1) {
            Err(ExecutionError::IntrinsicCatalogueTooLarge(count, limit)) => {
                assert_eq!(count, INTRINSIC_INDEX_LIMIT + 1);
                assert_eq!(limit, INTRINSIC_INDEX_LIMIT);
            }
            other => panic!("expected IntrinsicCatalogueTooLarge, found {other:?}"),
        }
    }

    /// eu-xind0.24: the built-ins that still hold raw pointers are the ones
    /// `raw_intrinsics.txt` lists. The list only shrinks: a new built-in is
    /// `Rooted`, and one that is converted comes off it.
    ///
    /// Fault injection: marking PARMAP `Raw`, or taking a name off the list
    /// without converting it, fails this test.
    #[test]
    fn no_new_built_in_holds_raw_pointers() {
        let listed: Vec<&str> = include_str!("raw_intrinsics.txt").lines().collect();
        let mut raw: Vec<&str> = implementations()
            .iter()
            .filter(|b| b.body() == Body::Raw)
            .map(|b| b.name())
            .collect();
        raw.sort_unstable();
        let added: Vec<_> = raw.iter().filter(|n| !listed.contains(n)).collect();
        let converted: Vec<_> = listed.iter().filter(|n| !raw.contains(n)).collect();
        assert!(
            added.is_empty(),
            "write these as `Rooted` (docs/development/gc-implementation.md): {added:?}"
        );
        assert!(
            converted.is_empty(),
            "take these off raw_intrinsics.txt, now that they are not `Raw`: {converted:?}"
        );
        assert_eq!(raw, listed, "the list is sorted, and names each once");
    }
}

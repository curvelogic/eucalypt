//! Intrinsic info
use crate::common::sourcemap::Smid;
use crate::core::expr::{acore, core, RcExpr};
use crate::eval::error::ExecutionError;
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

lazy_static! {
    static ref INTRINSICS: Vec<Intrinsic> = vec![
        Intrinsic {
            name: "LOOKUP", // allows str or sym?
            ty: function(vec![block(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
        },
        Intrinsic {
            name: "LOOKUPOR", // boxed sym
            ty: function(vec![block(), unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
        },
        Intrinsic {
            name: "RENDER",
            ty: arrow(any(), unit()),
            strict: vec![0],
        },
        Intrinsic {
            name: "EMIT0",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic {
            name: "EMITT",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic {
            name: "EMITF",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic {
            name: "EMITx",
            ty: function(vec![any(), unit()]).unwrap(),
            strict: vec![0],
        },
        Intrinsic {
            name: "IF",
            ty: function(vec![bool_(), any(), any(), any()]).unwrap(),
            strict: vec![0],
            // The then- and else-branch (args 1 and 2) are each
            // evaluated at most once — only the chosen branch is
            // entered — so they don't benefit from Update
            // continuations.  Marking them single-use prevents
            // O(N) Update-continuation accumulation in tail-
            // recursive conditionals.
        },
        Intrinsic {
            name: "EQ",
            ty: function(vec![any(), any(), bool_()]).unwrap(),
            strict: vec![0, 1],
        },
    Intrinsic {
            name: "NULL",
            ty: unit(),
            strict: vec![],
    },
    Intrinsic {
            name: "ADD",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "SUB",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "MUL",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "DIV",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "PANIC",
            ty: function(vec![str_(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "BLOCK",
            ty: function(vec![list(), block()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "KV", // KV can take block KV or list and return block KV
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "MATCHES_KEY",
            ty: function(vec![unk(), sym(), bool_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "EXTRACT_VALUE", // can take any key-value form
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "AND",
            ty: function(vec![bool_(), bool_(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "OR",
            ty: function(vec![bool_(), bool_(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "NOT",
            ty: function(vec![bool_(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "TRUE",
            ty: bool_(),
            strict: vec![],
    },
    Intrinsic {
            name: "FALSE",
            ty: bool_(),
            strict: vec![],
    },
        Intrinsic {
            name: "RENDER_ITEMS",
            ty: arrow(any(), unit()),
            strict: vec![0],
        },
        Intrinsic {
            name: "RENDER_BLOCK_ITEMS",
            ty: arrow(any(), unit()),
            strict: vec![0],
        },
        Intrinsic {
            name: "RENDER_KV",
            ty: arrow(any(), unit()),
            strict: vec![0],
         },
        Intrinsic {
            name: "EMIT[",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic {
            name: "EMIT]",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic {
            name: "EMIT{",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic {
            name: "EMIT}",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic {
            name: "SATURATED",
            ty: arrow(any(), bool_()),
            strict: vec![0],
        },
        Intrinsic {
            name: "RENDER_DOC",
            ty: arrow(any(), unit()),
            strict: vec![0],
        },
        Intrinsic {
            name: "EMIT<",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic {
            name: "EMIT>",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic {
            name: "LOOKUPOR#",
            ty: function(vec![block(), unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
        },
        Intrinsic {
            name: "CONS",
            ty: function(vec![any(), list(), list()]).unwrap(),
            strict: vec![],
        },
    Intrinsic {
            name: "NIL",
            ty: list(),
            strict: vec![],
    },
    Intrinsic {
            name: "HEAD",
            ty: function(vec![list(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "TAIL",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "MERGE",
            ty: function(vec![record(), record(), record()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "ELEMENTS",
            ty: function(vec![record(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "META",
            ty: function(vec![any(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "WITHMETA",
            ty: function(vec![any(), any(), unk()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "LT",
            ty: function(vec![num(), num(), bool_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "GT",
            ty: function(vec![num(), num(), bool_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "LTE",
            ty: function(vec![num(), num(), bool_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "GTE",
            ty: function(vec![num(), num(), bool_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "MOD",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "FLOOR",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "CEILING",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "STR",
            ty: function(vec![any(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "SPLIT",
            ty: function(vec![str_(), str_(), list()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "MATCH",
            ty: function(vec![str_(), str_(), list()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "MATCHES",
            ty: function(vec![str_(), str_(), list()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "JOIN",
            ty: function(vec![list(), str_(), str_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "LETTERS",
            ty: function(vec![str_(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "FMT",
            ty: function(vec![any(), str_(), str_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "UPPER",
            ty: function(vec![str_(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "LOWER",
            ty: function(vec![str_(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "SYM",
            ty: function(vec![str_(), sym()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "seqStrList",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "DEKV",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "EXTRACT_KEY", // can take any key-value form
            ty: function(vec![unk(), sym()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "PACK_PAIR", // can take any key-value form
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "BLOCK_PAIR", // can take any key-value form
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "MERGEWITH",
            ty: function(vec![record(), record(), unk(), record()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "DEEPMERGE",
            ty: function(vec![any(), any(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "NUMPARSE",
            ty: function(vec![str_(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ZDT",
            ty: function(vec![num(), num(), num(), num(), num(), num(), str_(), zdt()]).unwrap(),
            strict: vec![0, 1, 2, 3, 4, 5, 6],
    },
    Intrinsic {
            name: "ZDT.FROM_EPOCH",
            ty: function(vec![num(), zdt()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ZDT.FIELDS",
            ty: function(vec![zdt(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "IFIELDS",
            ty: function(vec![num(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ZDT.PARSE",
            ty: function(vec![str_(), zdt()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ZDT.FORMAT",
            ty: function(vec![zdt(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "SUPPRESSES",
            ty: function(vec![record(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "K[]",
            ty: list(),
            strict: vec![],
    },
    Intrinsic {
            name: "K{}",
            ty: record(),
            strict: vec![],
    },
    Intrinsic {
            name: "DQ",
            ty: str_(),
            strict: vec![],
    },
    Intrinsic {
            name: "EMITTAGx",
            ty: function(vec![str_(), any(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "EMITTAG[",
            ty: function(vec![str_(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "EMITTAG{",
            ty: function(vec![str_(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "TAG",
            ty: function(vec![record(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "REQUIRES",
            ty: function(vec![str_(), unit()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "BASE64_ENCODE",
            ty: function(vec![str_(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "BASE64_DECODE",
            ty: function(vec![str_(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "SHA256",
            ty: function(vec![str_(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "SET.EMPTY",
            ty: unk(),
            strict: vec![],
    },
    Intrinsic {
            name: "SET.OF",
            ty: function(vec![list(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "SET.TO_LIST",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "SET.ADD",
            ty: function(vec![unk(), any(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "SET.REMOVE",
            ty: function(vec![unk(), any(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "SET.CONTAINS",
            ty: function(vec![unk(), any(), bool_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "SET.SIZE",
            ty: function(vec![unk(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "SET.UNION",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "SET.INTERSECT",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "SET.DIFF",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ISBLOCK",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ISLIST",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "RAWMETA",
            ty: function(vec![any(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "PRODUCER_NEXT",
            ty: function(vec![num(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "LOOKUP_FAIL",
            ty: function(vec![sym(), block(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "POW",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "PDIV",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "QUOT",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "REM",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "seqNumList",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "SORT_NUM_LIST",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "GRAPH_UNION_FIND",
            ty: function(vec![list(), num(), list()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "GRAPH_TOPO_SORT",
            ty: function(vec![list(), num(), list()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "GRAPH_KRUSKAL_EDGES",
            ty: function(vec![list(), num(), list()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "RUNNING_MAX",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "RUNNING_MIN",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "RUNNING_SUM",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "BITAND",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "BITOR",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "BITXOR",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "BITNOT",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "SHL",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "SHR",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "POPCOUNT",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "CTZ",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "CLZ",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "LIST.NTH",
            ty: function(vec![list(), num(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "LIST.DROP",
            ty: function(vec![num(), list(), list()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.ZEROS",
            ty: function(vec![list(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ARRAY.FILL",
            ty: function(vec![list(), num(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.FROM_FLAT",
            ty: function(vec![list(), list(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.GET",
            ty: function(vec![unk(), list(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.SET",
            ty: function(vec![unk(), list(), num(), unk()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic {
            name: "ARRAY.SHAPE",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ARRAY.RANK",
            ty: function(vec![unk(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ARRAY.LENGTH",
            ty: function(vec![unk(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ARRAY.TO_LIST",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ARRAY.ISARRAY",
            ty: function(vec![unk(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ARRAY.TRANSPOSE",
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ARRAY.RESHAPE",
            ty: function(vec![unk(), list(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.SLICE",
            ty: function(vec![unk(), num(), num(), unk()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic {
            name: "ARRAY.ADD",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.SUB",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.MUL",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.DIV",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY_INDICES",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ARRAY_NEIGHBOURS",
            ty: function(vec![list(), list(), num(), unk(), list()]).unwrap(),
            strict: vec![0, 1, 2, 3],
    },
    Intrinsic {
            name: "IO_RETURN",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "IO_BIND",
            ty: function(vec![unk(), unk(), unk(), unk()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "IO_ACTION",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "RENDER_TO_STRING",
            ty: function(vec![any(), sym(), str_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "PARSE_STRING",
            ty: function(vec![sym(), str_(), any()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "STR_REPLACE",
            ty: function(vec![str_(), str_(), str_(), str_()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic {
            name: "STR_CONTAINS",
            ty: function(vec![str_(), str_(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "STR_TRIM",
            ty: function(vec![str_(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "DBG_REPR",
            ty: function(vec![unk(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "EXPECT",
            ty: function(vec![unk(), str_(), bool_(), unk(), unk()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic {
            name: "DBG",
            ty: function(vec![str_(), str_(), unk(), unk()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic {
            name: "ISNUMBER",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ISSTRING",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ISSYMBOL",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ISBOOL",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ISTYPEDATA",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "VEC.OF",
            ty: function(vec![list(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "VEC.LEN",
            ty: function(vec![unk(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "VEC.NTH",
            ty: function(vec![num(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "VEC.SLICE",
            ty: function(vec![num(), num(), unk(), unk()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic {
            name: "VEC.SAMPLE",
            ty: function(vec![list(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "VEC.SHUFFLE",
            ty: function(vec![list(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "VEC.TO_LIST",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "OS",
            ty: str_(),
            strict: vec![],
    },
    Intrinsic {
            name: "ARCH",
            ty: str_(),
            strict: vec![],
    },
    Intrinsic {
            name: "SET.SAMPLE",
            ty: function(vec![list(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "seqList",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "SAFE_LOOKUP",
            ty: function(vec![any(), any(), any()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "STREAM_NEW",
            ty: function(vec![num(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "STREAM_VALUE",
            ty: function(vec![unk(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "STREAM_ADVANCE",
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "STREAM_FLOAT",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "STREAM_INT",
            ty: function(vec![num(), unk(), list()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "STREAM_SPLIT",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "HEAD_EMPTY_ERR",
            ty: function(vec![unk()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "TAIL_EMPTY_ERR",
            ty: function(vec![unk()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "COND",
            ty: function(vec![list(), any()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "CLAUSE",
            ty: function(vec![any(), any(), any()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "NILP",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "TRACE_ENTRY",
            // name_str -> args_list -> strict_bool -> body -> body
            ty: function(vec![str_(), list(), bool_(), unk(), unk()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic {
            name: "TRACE_EXIT",
            // name_str -> value -> strict_bool -> value
            // value (arg 1) is NOT strict — kept lazy so peek mode works
            ty: function(vec![str_(), unk(), bool_(), unk()]).unwrap(),
            strict: vec![0, 2],
    },
    Intrinsic {
            name: "TYPE_TO_DATA",
            ty: function(vec![any(), any()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "TYPE_FROM_STRING",
            ty: function(vec![str_(), any()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ISZDT",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "CONTRACT_FAIL",
            ty: function(vec![str_(), list(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            // par-map: sym -> (a -> b) -> [a] -> [b]. The leading symbol names
            // the surface combinator (`:par-map`, `:par-sum`, ...) so a boundary
            // error reports the one the user actually wrote — the reductions are
            // prelude wrappers over this same primitive. Args 0 (the name) and 2
            // (xs) are strict, so the wrapper forces the name and the spine head
            // before the parallel driver runs.
            name: "PARMAP",
            ty: function(vec![sym(), any(), list(), list()]).unwrap(),
            strict: vec![0, 2],
    },
    Intrinsic {
            // Spine-only forcing sibling of seqList: walks a list to its end
            // via the compile-time force DSL, without touching/unboxing
            // element heads and without rebuilding. Used by PARMAP's own
            // wrapper() to force xs's spine ahead of the parallel driver.
            name: "seqSpine",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "seqKey",
            ty: function(vec![any(), any()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "seqDictPairs",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "DICT.OF",
            ty: function(vec![list(), dict_type()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "DICT.TO_LIST",
            ty: function(vec![dict_type(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "DICT.GET",
            ty: function(vec![any(), dict_type(), any()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "DICT.GET_OR",
            ty: function(vec![any(), any(), dict_type(), any()]).unwrap(),
            strict: vec![0, 2],
    },
    Intrinsic {
            name: "DICT.ASSOC",
            ty: function(vec![any(), any(), dict_type(), dict_type()]).unwrap(),
            strict: vec![0, 2],
    },
    Intrinsic {
            name: "DICT.DISSOC",
            ty: function(vec![any(), dict_type(), dict_type()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "DICT.CONTAINS",
            ty: function(vec![any(), dict_type(), bool_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "DICT.SIZE",
            ty: function(vec![dict_type(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "DICT.KEYS",
            ty: function(vec![dict_type(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "DICT.VALUES",
            ty: function(vec![dict_type(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "DICT.MIN",
            ty: function(vec![dict_type(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "DICT.MAX",
            ty: function(vec![dict_type(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "DICT.POP_MIN",
            ty: function(vec![dict_type(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "DICT.POP_MAX",
            ty: function(vec![dict_type(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "DICT.RANGE",
            ty: function(vec![any(), any(), dict_type(), dict_type()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic {
            name: "DICT.UPDATE",
            ty: function(vec![any(), any(), any(), dict_type(), dict_type()]).unwrap(),
            strict: vec![0, 3],
    },
    Intrinsic {
            name: "DICT.UPDATE_STRICT",
            ty: function(vec![any(), any(), any(), dict_type(), dict_type()]).unwrap(),
            strict: vec![0, 3],
    },
    Intrinsic {
            name: "DICT.MERGE_WITH",
            ty: function(vec![any(), dict_type(), dict_type(), dict_type()]).unwrap(),
            strict: vec![1, 2],
    },
    Intrinsic {
            name: "DICT.TO_BLOCK",
            ty: function(vec![dict_type(), block()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "DICT.RENDER_VIEW",
            ty: function(vec![any(), any()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "MULMOD",
            ty: function(vec![num(), num(), num(), num()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic {
            name: "POWMOD",
            ty: function(vec![num(), num(), num(), num()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic {
            name: "MODINV",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "MD5",
            ty: function(vec![str_(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "CODE_POINTS",
            ty: function(vec![str_(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "FROM_CODE_POINTS",
            ty: function(vec![list(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "CODE_POINT",
            ty: function(vec![str_(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "OF_CODE_POINT",
            ty: function(vec![num(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            // SEQ(a, b): force `a` to weak head normal form, return `b`.
            // Strict in arg 0 only; `b` is entered in tail position, so
            // it is demanded lazily-once (see analyse_demand).
            name: "SEQ",
            ty: function(vec![any(), any(), any()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            // MATCHES_WITH(s, re): all matches of `re` in `s` in one pass,
            // each as [whole, g1, ...].
            name: "MATCHES_WITH",
            ty: function(vec![str_(), str_(), list()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            // DICT.MERGE_WITH_STRICT(f, a, b): as DICT.MERGE_WITH, with
            // each combined value evaluated before the dict is returned.
            name: "DICT.MERGE_WITH_STRICT",
            ty: function(vec![any(), dict_type(), dict_type(), dict_type()]).unwrap(),
            strict: vec![1, 2],
    },
    Intrinsic {
            // seqListThen(xs, r): force each element of xs, then return r.
            name: "seqListThen",
            ty: function(vec![list(), any(), any()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "LN",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "LOG2",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "LOG10",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "EXP",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "SQRT",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            // ILOG(b, n): exact integer floor logarithm.
            name: "ILOG",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            // MERGE_FAST(lcons, rcons): internal fast path tried first by
            // MERGE's wrapper (eu-5ehp6). Returns the merged entry list
            // when both entry lists can be read without forcing anything,
            // or Unit to send MERGE down its ordinary path. Never forces
            // its arguments.
            name: "MERGE_FAST",
            ty: function(vec![list(), list(), unk()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "SET.MIN",
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "SET.MAX",
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "SET.POP_MIN",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "SET.POP_MAX",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ARRAY.OF",
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ARRAY.PUT",
            ty: function(vec![num(), num(), unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1, 2, 3],
    },
    Intrinsic {
            name: "ARRAY.SWAP",
            ty: function(vec![num(), num(), num(), unk(), unk()]).unwrap(),
            strict: vec![0, 1, 2, 3],
    },
    Intrinsic {
            name: "ARRAY.DIM",
            ty: function(vec![num(), unk(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.UNSTACK",
            ty: function(vec![num(), unk(), list()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.STACK",
            ty: function(vec![num(), list(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.CONCAT",
            ty: function(vec![num(), list(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.EYE",
            ty: function(vec![num(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            // ROUND(x): nearest integer, halves away from zero.
            name: "ROUND",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            // TRUNC(x): integer part, truncating towards zero.
            name: "TRUNC",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ARRAY.SUM",
            ty: function(vec![num(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.MAX",
            ty: function(vec![num(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.MIN",
            ty: function(vec![num(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.ARGMAX",
            ty: function(vec![num(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.ARGMIN",
            ty: function(vec![num(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.ABS",
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ARRAY.NEG",
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic {
            name: "ARRAY.DOT",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.MATMUL",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic {
            name: "ARRAY.CLOSE",
            ty: function(vec![num(), unk(), unk(), bool_()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic { // 263
            // DISTINCT_ENTRIES(packed): internal, for BLOCK's wrapper. The
            // entries of a list packed with their keys, the later of any two
            // with the same key.
            name: "DISTINCT_ENTRIES",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "RENDER_OMIT",
            ty: function(vec![any(), any(), unit()]).unwrap(),
            strict: vec![],
    },
    Intrinsic {
            name: "MAY_SUPPRESS",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![],
    },
    ];
}

/// Find the index of the intrinisc with the specified name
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
}

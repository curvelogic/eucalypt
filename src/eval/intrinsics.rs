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
        Intrinsic { // 0
            name: "LOOKUP", // allows str or sym?
            ty: function(vec![block(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
        },
        Intrinsic { // 1
            name: "LOOKUPOR", // boxed sym
            ty: function(vec![block(), unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
        },
        Intrinsic { // 2
            name: "RENDER",
            ty: arrow(any(), unit()),
            strict: vec![0],
        },
        Intrinsic { // 3
            name: "EMIT0",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic { // 4
            name: "EMITT",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic { // 5
            name: "EMITF",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic { // 6
            name: "EMITx",
            ty: function(vec![any(), unit()]).unwrap(),
            strict: vec![0],
        },
        Intrinsic { // 7
            name: "NV.EMIT[*]", // not implemented
            ty: function(vec![list(), unit()]).unwrap(),
            strict: vec![0],
        },
        Intrinsic { // 8
            name: "NV.EMIT{*}", // not implemented
            ty: function(vec![block(), unit()]).unwrap(),
            strict: vec![0],
        },
        Intrinsic { // 9
            name: "Emit.RenderKV",
            ty: function(vec![sym(), any(), unit()]).unwrap(),
            strict: vec![0, 1],
        },
        Intrinsic { // 10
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
        Intrinsic { // 11
            name: "EQ",
            ty: function(vec![any(), any(), bool_()]).unwrap(),
            strict: vec![0, 1],
        },
        Intrinsic { // 12
            name: "NV.ALL[*]",
            ty: unit(),
            strict: vec![], // special case handling
        },
    Intrinsic { //13
            name: "NULL",
            ty: unit(),
            strict: vec![],
    },
    Intrinsic { // 14
            name: "ADD",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 15
            name: "SUB",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 16
            name: "MUL",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 17
            name: "DIV",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 18
            name: "PANIC",
            ty: function(vec![str_(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 19
            name: "BLOCK",
            ty: function(vec![list(), block()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 20
            name: "KV", // KV can take block KV or list and return block KV
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 21
            name: "MATCHES_KEY",
            ty: function(vec![unk(), sym(), bool_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 22
            name: "EXTRACT_VALUE", // can take any key-value form
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 23
            name: "AND",
            ty: function(vec![bool_(), bool_(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 24
            name: "OR",
            ty: function(vec![bool_(), bool_(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 25
            name: "NOT",
            ty: function(vec![bool_(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 26
            name: "TRUE",
            ty: bool_(),
            strict: vec![],
    },
    Intrinsic { // 27
            name: "FALSE",
            ty: bool_(),
            strict: vec![],
    },
        Intrinsic { // 28
            name: "RENDER_ITEMS",
            ty: arrow(any(), unit()),
            strict: vec![0],
        },
        Intrinsic { // 29
            name: "RENDER_BLOCK_ITEMS",
            ty: arrow(any(), unit()),
            strict: vec![0],
        },
        Intrinsic { // 30
            name: "RENDER_KV",
            ty: arrow(any(), unit()),
            strict: vec![0],
         },
        Intrinsic { // 31
            name: "EMIT[",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic { // 32
            name: "EMIT]",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic { // 33
            name: "EMIT{",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic { // 34
            name: "EMIT}",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic { // 35
            name: "SATURATED",
            ty: arrow(any(), bool_()),
            strict: vec![0],
        },
        Intrinsic { // 36
            name: "RENDER_DOC",
            ty: arrow(any(), unit()),
            strict: vec![0],
        },
        Intrinsic { // 37
            name: "EMIT<",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic { // 38
            name: "EMIT>",
            ty: unit(),
            strict: vec![],
        },
        Intrinsic { // 39
            name: "LOOKUPOR#",
            ty: function(vec![block(), unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
        },
        Intrinsic { // 40
            name: "CONS",
            ty: function(vec![any(), list(), list()]).unwrap(),
            strict: vec![],
        },
    Intrinsic { //41
            name: "NIL",
            ty: list(),
            strict: vec![],
    },
    Intrinsic { //42
            name: "HEAD",
            ty: function(vec![list(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { //43
            name: "TAIL",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { //44
            name: "REVERSE",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { //45
            name: "MERGE",
            ty: function(vec![record(), record(), record()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { //46
            name: "ELEMENTS",
            ty: function(vec![record(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { //47
            name: "META",
            ty: function(vec![any(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { //48
            name: "WITHMETA",
            ty: function(vec![any(), any(), unk()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 49
            name: "LT",
            ty: function(vec![num(), num(), bool_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 50
            name: "GT",
            ty: function(vec![num(), num(), bool_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 51
            name: "LTE",
            ty: function(vec![num(), num(), bool_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 52
            name: "GTE",
            ty: function(vec![num(), num(), bool_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 53
            name: "MOD",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 54
            name: "FLOOR",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 55
            name: "CEILING",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 56
            name: "STR",
            ty: function(vec![any(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 57
            name: "SPLIT",
            ty: function(vec![str_(), str_(), list()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 58
            name: "MATCH",
            ty: function(vec![str_(), str_(), list()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 59
            name: "MATCHES",
            ty: function(vec![str_(), str_(), list()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 60
            name: "JOIN",
            ty: function(vec![list(), str_(), str_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 61
            name: "LETTERS",
            ty: function(vec![str_(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 62
            name: "FMT",
            ty: function(vec![any(), str_(), str_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 63
            name: "UPPER",
            ty: function(vec![str_(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 64
            name: "LOWER",
            ty: function(vec![str_(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 65
            name: "SYM",
            ty: function(vec![str_(), sym()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 66
            name: "seqStrList",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 67
            name: "DEKV",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 68
            name: "EXTRACT_KEY", // can take any key-value form
            ty: function(vec![unk(), sym()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 69
            name: "PACK_PAIR", // can take any key-value form
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 70
            name: "BLOCK_PAIR", // can take any key-value form
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 71
            name: "MERGEWITH",
            ty: function(vec![record(), record(), unk(), record()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 72
            name: "DEEPMERGE",
            ty: function(vec![any(), any(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 73
            name: "NUMPARSE",
            ty: function(vec![str_(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 74
            name: "ZDT",
            ty: function(vec![num(), num(), num(), num(), num(), num(), str_(), zdt()]).unwrap(),
            strict: vec![0, 1, 2, 3, 4, 5, 6],
    },
    Intrinsic { // 75
            name: "ZDT.FROM_EPOCH",
            ty: function(vec![num(), zdt()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 76
            name: "ZDT.FIELDS",
            ty: function(vec![zdt(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 77
            name: "IFIELDS",
            ty: function(vec![num(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 78
            name: "ZDT.PARSE",
            ty: function(vec![str_(), zdt()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 79
            name: "ZDT.FORMAT",
            ty: function(vec![zdt(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 80
            name: "SUPPRESSES",
            ty: function(vec![record(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 81
            name: "KNIL",
            ty: unit(),
            strict: vec![],
    },
    Intrinsic { // 82
            name: "K[]",
            ty: list(),
            strict: vec![],
    },
    Intrinsic { // 83
            name: "K{}",
            ty: record(),
            strict: vec![],
    },
    Intrinsic { // 84
            name: "DQ",
            ty: str_(),
            strict: vec![],
    },
    Intrinsic { // 85
            name: "EMITTAGx",
            ty: function(vec![str_(), any(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 86
            name: "EMITTAG[",
            ty: function(vec![str_(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 87
            name: "EMITTAG{",
            ty: function(vec![str_(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 88
            name: "TAG",
            ty: function(vec![record(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 89
            name: "REQUIRES",
            ty: function(vec![str_(), unit()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 90
            name: "BASE64_ENCODE",
            ty: function(vec![str_(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 91
            name: "BASE64_DECODE",
            ty: function(vec![str_(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 92
            name: "SHA256",
            ty: function(vec![str_(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 93
            name: "SET.EMPTY",
            ty: unk(),
            strict: vec![],
    },
    Intrinsic { // 94
            name: "SET.OF",
            ty: function(vec![list(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 95
            name: "SET.TO_LIST",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 96
            name: "SET.ADD",
            ty: function(vec![unk(), any(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 97
            name: "SET.REMOVE",
            ty: function(vec![unk(), any(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 98
            name: "SET.CONTAINS",
            ty: function(vec![unk(), any(), bool_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 99
            name: "SET.SIZE",
            ty: function(vec![unk(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 100
            name: "SET.UNION",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 101
            name: "SET.INTERSECT",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 102
            name: "SET.DIFF",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 103
            name: "ISBLOCK",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 104
            name: "ISLIST",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 105
            name: "RAWMETA",
            ty: function(vec![any(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 106
            name: "PRODUCER_NEXT",
            ty: function(vec![num(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 107
            name: "LOOKUP_FAIL",
            ty: function(vec![sym(), block(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 108
            name: "POW",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 109
            name: "PDIV",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 110
            name: "QUOT",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 111
            name: "REM",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 112
            name: "seqNumList",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 113
            name: "SORT_NUM_LIST",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 114
            name: "GRAPH_UNION_FIND",
            ty: function(vec![list(), num(), list()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 115
            name: "GRAPH_TOPO_SORT",
            ty: function(vec![list(), num(), list()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 116
            name: "GRAPH_KRUSKAL_EDGES",
            ty: function(vec![list(), num(), list()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 117
            name: "RUNNING_MAX",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 118
            name: "RUNNING_MIN",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 119
            name: "RUNNING_SUM",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 120
            name: "BITAND",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 121
            name: "BITOR",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 122
            name: "BITXOR",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 123
            name: "BITNOT",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 124
            name: "SHL",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 125
            name: "SHR",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 126
            name: "POPCOUNT",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 127
            name: "CTZ",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 128
            name: "CLZ",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 129
            name: "LIST.NTH",
            ty: function(vec![list(), num(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 130
            name: "LIST.DROP",
            ty: function(vec![num(), list(), list()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 131
            name: "ASSERT_FAIL",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 132
            name: "ARRAY.ZEROS",
            ty: function(vec![list(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 133
            name: "ARRAY.FILL",
            ty: function(vec![list(), num(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 134
            name: "ARRAY.FROM_FLAT",
            ty: function(vec![list(), list(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 135
            name: "ARRAY.GET",
            ty: function(vec![unk(), list(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 136
            name: "ARRAY.SET",
            ty: function(vec![unk(), list(), num(), unk()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic { // 137
            name: "ARRAY.SHAPE",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 138
            name: "ARRAY.RANK",
            ty: function(vec![unk(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 139
            name: "ARRAY.LENGTH",
            ty: function(vec![unk(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 140
            name: "ARRAY.TO_LIST",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 141
            name: "ARRAY.ISARRAY",
            ty: function(vec![unk(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 142
            name: "ARRAY.TRANSPOSE",
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 143
            name: "ARRAY.RESHAPE",
            ty: function(vec![unk(), list(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 144
            name: "ARRAY.SLICE",
            ty: function(vec![unk(), num(), num(), unk()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic { // 145
            name: "ARRAY.ADD",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 146
            name: "ARRAY.SUB",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 147
            name: "ARRAY.MUL",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 148
            name: "ARRAY.DIV",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 149
            name: "ARRAY_INDICES",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 150
            name: "ARRAY_NEIGHBOURS",
            ty: function(vec![list(), list(), num(), unk(), list()]).unwrap(),
            strict: vec![0, 1, 2, 3],
    },
    Intrinsic { // 151
            name: "IO_RETURN",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 152
            name: "IO_BIND",
            ty: function(vec![unk(), unk(), unk(), unk()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 153
            name: "IO_ACTION",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 154
            name: "RENDER_TO_STRING",
            ty: function(vec![any(), sym(), str_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 155
            name: "PARSE_STRING",
            ty: function(vec![sym(), str_(), any()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 156
            name: "STR_REPLACE",
            ty: function(vec![str_(), str_(), str_(), str_()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic { // 157
            name: "STR_CONTAINS",
            ty: function(vec![str_(), str_(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 158
            name: "STR_TRIM",
            ty: function(vec![str_(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 159
            name: "DBG_REPR",
            ty: function(vec![unk(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 160
            name: "EXPECT",
            ty: function(vec![unk(), str_(), bool_(), unk(), unk()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic { // 161
            name: "DBG",
            ty: function(vec![str_(), str_(), unk(), unk()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic { // 162
            name: "ISNUMBER",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 163
            name: "ISSTRING",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 164
            name: "ISSYMBOL",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 165
            name: "ISBOOL",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 166
            name: "ISTYPEDATA",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 167
            name: "VEC.OF",
            ty: function(vec![list(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 167
            name: "VEC.LEN",
            ty: function(vec![unk(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 168
            name: "VEC.NTH",
            ty: function(vec![num(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 169
            name: "VEC.SLICE",
            ty: function(vec![num(), num(), unk(), unk()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic { // 170
            name: "VEC.SAMPLE",
            ty: function(vec![list(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 171
            name: "VEC.SHUFFLE",
            ty: function(vec![list(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 172
            name: "VEC.TO_LIST",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 173
            name: "OS",
            ty: str_(),
            strict: vec![],
    },
    Intrinsic { // 174
            name: "ARCH",
            ty: str_(),
            strict: vec![],
    },
    Intrinsic { // 175
            name: "SET.SAMPLE",
            ty: function(vec![list(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 176
            name: "seqList",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 177
            name: "SAFE_LOOKUP",
            ty: function(vec![any(), any(), any()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 178
            name: "STREAM_NEW",
            ty: function(vec![num(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 179
            name: "STREAM_VALUE",
            ty: function(vec![unk(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 180
            name: "STREAM_ADVANCE",
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 181
            name: "STREAM_FLOAT",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 182
            name: "STREAM_INT",
            ty: function(vec![num(), unk(), list()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 183
            name: "STREAM_SPLIT",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 184 — test-only, not registered in production runtime
            name: "__FORCE_WHNF",
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 185
            name: "HEAD_EMPTY_ERR",
            ty: function(vec![unk()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 186
            name: "TAIL_EMPTY_ERR",
            ty: function(vec![unk()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 187
            name: "COND",
            ty: function(vec![list(), any()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 188
            name: "CLAUSE",
            ty: function(vec![any(), any(), any()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 189
            name: "NILP",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 190
            name: "TRACE_ENTRY",
            // name_str -> args_list -> strict_bool -> body -> body
            ty: function(vec![str_(), list(), bool_(), unk(), unk()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic { // 191
            name: "TRACE_EXIT",
            // name_str -> value -> strict_bool -> value
            // value (arg 1) is NOT strict — kept lazy so peek mode works
            ty: function(vec![str_(), unk(), bool_(), unk()]).unwrap(),
            strict: vec![0, 2],
    },
    Intrinsic { // 192
            name: "TYPE_TO_DATA",
            ty: function(vec![any(), any()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 193
            name: "TYPE_FROM_STRING",
            ty: function(vec![str_(), any()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 194
            name: "ISZDT",
            ty: function(vec![any(), bool_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 195
            name: "CONTRACT_FAIL",
            ty: function(vec![str_(), list(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 196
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
    Intrinsic { // 197
            // Spine-only forcing sibling of seqList: walks a list to its end
            // via the compile-time force DSL, without touching/unboxing
            // element heads and without rebuilding. Used by PARMAP's own
            // wrapper() to force xs's spine ahead of the parallel driver.
            name: "seqSpine",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 198
            name: "seqKey",
            ty: function(vec![any(), any()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 199
            name: "seqDictPairs",
            ty: function(vec![list(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 200
            name: "DICT.OF",
            ty: function(vec![list(), dict_type()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 201
            name: "DICT.TO_LIST",
            ty: function(vec![dict_type(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 202
            name: "DICT.GET",
            ty: function(vec![any(), dict_type(), any()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 203
            name: "DICT.GET_OR",
            ty: function(vec![any(), any(), dict_type(), any()]).unwrap(),
            strict: vec![0, 2],
    },
    Intrinsic { // 204
            name: "DICT.ASSOC",
            ty: function(vec![any(), any(), dict_type(), dict_type()]).unwrap(),
            strict: vec![0, 2],
    },
    Intrinsic { // 205
            name: "DICT.DISSOC",
            ty: function(vec![any(), dict_type(), dict_type()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 206
            name: "DICT.CONTAINS",
            ty: function(vec![any(), dict_type(), bool_()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 207
            name: "DICT.SIZE",
            ty: function(vec![dict_type(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 208
            name: "DICT.KEYS",
            ty: function(vec![dict_type(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 209
            name: "DICT.VALUES",
            ty: function(vec![dict_type(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 210
            name: "DICT.MIN",
            ty: function(vec![dict_type(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 211
            name: "DICT.MAX",
            ty: function(vec![dict_type(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 212
            name: "DICT.POP_MIN",
            ty: function(vec![dict_type(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 213
            name: "DICT.POP_MAX",
            ty: function(vec![dict_type(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 214
            name: "DICT.RANGE",
            ty: function(vec![any(), any(), dict_type(), dict_type()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic { // 215
            name: "DICT.UPDATE",
            ty: function(vec![any(), any(), any(), dict_type(), dict_type()]).unwrap(),
            strict: vec![0, 3],
    },
    Intrinsic { // 216
            name: "DICT.UPDATE_STRICT",
            ty: function(vec![any(), any(), any(), dict_type(), dict_type()]).unwrap(),
            strict: vec![0, 3],
    },
    Intrinsic { // 217
            name: "DICT.MERGE_WITH",
            ty: function(vec![any(), dict_type(), dict_type(), dict_type()]).unwrap(),
            strict: vec![1, 2],
    },
    Intrinsic { // 218
            name: "DICT.TO_BLOCK",
            ty: function(vec![dict_type(), block()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 219
            name: "DICT.RENDER_VIEW",
            ty: function(vec![any(), any()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 220
            name: "MULMOD",
            ty: function(vec![num(), num(), num(), num()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic { // 221
            name: "POWMOD",
            ty: function(vec![num(), num(), num(), num()]).unwrap(),
            strict: vec![0, 1, 2],
    },
    Intrinsic { // 222
            name: "MODINV",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 223
            name: "MD5",
            ty: function(vec![str_(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 224
            name: "CODE_POINTS",
            ty: function(vec![str_(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 225
            name: "FROM_CODE_POINTS",
            ty: function(vec![list(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 226
            name: "CODE_POINT",
            ty: function(vec![str_(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 227
            name: "OF_CODE_POINT",
            ty: function(vec![num(), str_()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 228
            // SEQ(a, b): force `a` to weak head normal form, return `b`.
            // Strict in arg 0 only; `b` is entered in tail position, so
            // it is demanded lazily-once (see analyse_demand).
            name: "SEQ",
            ty: function(vec![any(), any(), any()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 229
            // MATCHES_WITH(s, re): all matches of `re` in `s` in one pass,
            // each as [whole, g1, ...].
            name: "MATCHES_WITH",
            ty: function(vec![str_(), str_(), list()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 230
            // DICT.MERGE_WITH_STRICT(f, a, b): as DICT.MERGE_WITH, with
            // each combined value evaluated before the dict is returned.
            name: "DICT.MERGE_WITH_STRICT",
            ty: function(vec![any(), dict_type(), dict_type(), dict_type()]).unwrap(),
            strict: vec![1, 2],
    },
    Intrinsic { // 231
            // seqListThen(xs, r): force each element of xs, then return r.
            name: "seqListThen",
            ty: function(vec![list(), any(), any()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 232
            name: "LN",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 233
            name: "LOG2",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 234
            name: "LOG10",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 235
            name: "EXP",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 236
            name: "SQRT",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 237
            // ILOG(b, n): exact integer floor logarithm.
            name: "ILOG",
            ty: function(vec![num(), num(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 238
            // MERGE_FAST(lcons, rcons): internal fast path tried first by
            // MERGE's wrapper (eu-5ehp6). Returns the merged entry list
            // when both entry lists can be read without forcing anything,
            // or Unit to send MERGE down its ordinary path. Never forces
            // its arguments.
            name: "MERGE_FAST",
            ty: function(vec![list(), list(), unk()]).unwrap(),
            strict: vec![],
    },
    Intrinsic { // 239
            name: "SET.MIN",
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 240
            name: "SET.MAX",
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 241
            name: "SET.POP_MIN",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 242
            name: "SET.POP_MAX",
            ty: function(vec![unk(), list()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 243
            name: "ARRAY.OF",
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 244
            name: "ARRAY.PUT",
            ty: function(vec![num(), num(), unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1, 2, 3],
    },
    Intrinsic { // 245
            name: "ARRAY.SWAP",
            ty: function(vec![num(), num(), num(), unk(), unk()]).unwrap(),
            strict: vec![0, 1, 2, 3],
    },
    Intrinsic { // 246
            name: "ARRAY.DIM",
            ty: function(vec![num(), unk(), num()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 247
            name: "ARRAY.UNSTACK",
            ty: function(vec![num(), unk(), list()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 248
            name: "ARRAY.STACK",
            ty: function(vec![num(), list(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 249
            name: "ARRAY.CONCAT",
            ty: function(vec![num(), list(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 250
            name: "ARRAY.EYE",
            ty: function(vec![num(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 251
            // ROUND(x): nearest integer, halves away from zero.
            name: "ROUND",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 252
            // TRUNC(x): integer part, truncating towards zero.
            name: "TRUNC",
            ty: function(vec![num(), num()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 253
            name: "ARRAY.SUM",
            ty: function(vec![num(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 254
            name: "ARRAY.MAX",
            ty: function(vec![num(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 255
            name: "ARRAY.MIN",
            ty: function(vec![num(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 256
            name: "ARRAY.ARGMAX",
            ty: function(vec![num(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 257
            name: "ARRAY.ARGMIN",
            ty: function(vec![num(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 258
            name: "ARRAY.ABS",
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 259
            name: "ARRAY.NEG",
            ty: function(vec![unk(), unk()]).unwrap(),
            strict: vec![0],
    },
    Intrinsic { // 260
            name: "ARRAY.DOT",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 261
            name: "ARRAY.MATMUL",
            ty: function(vec![unk(), unk(), unk()]).unwrap(),
            strict: vec![0, 1],
    },
    Intrinsic { // 262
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

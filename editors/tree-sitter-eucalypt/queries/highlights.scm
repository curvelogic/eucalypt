; Tree-sitter highlights for Eucalypt
; For use with Emacs tree-sitter mode and other editors
;
; Precedence: of two captures of the same node, the LATER pattern wins
; (the Neovim convention), and an inner node's capture overrides an
; enclosing node's. So general captures (punctuation, calls, prelude
; names) come first and the contexts that refine them (symbols,
; declarations, parameters, metadata) after.
; scripts/check-highlighting-consistency.js applies these captures the
; same way when it compares them with the LSP's semantic tokens.
; A pattern that captures several nodes must also follow every pattern
; that captures one of those nodes alone: tree-sitter-highlight drops the
; whole earlier match when a later pattern claims one of its nodes.

; Punctuation
":" @punctuation.delimiter
"," @punctuation.delimiter
"(" @punctuation.bracket
")" @punctuation.bracket
"[" @punctuation.bracket
"]" @punctuation.bracket
"{" @punctuation.bracket
"}" @punctuation.bracket
"`" @punctuation.special

; Idiot bracket expressions — the delimiters of a bracket pair are
; operators, as rowan marks them (eu-ioz21.8)
(bracket_open) @operator
(bracket_close) @operator

; Function application
(application
  (name
    (identifier) @function.call))

; Juxtaposed calls — f[1, 2] and g{a: 1}
(list_application
  (name
    (identifier) @function.call))
(block_application
  (name
    (identifier) @function.call))

; Built-in intrinsics (__XXX)
((identifier) @function.builtin
  (#match? @function.builtin "^__[A-Z]+$"))

; Prelude names: every public top-level name of lib/prelude.eu, and the
; language constants
; BEGIN GENERATED prelude-names
; (scripts/generate-prelude-names.js in editors/vscode; do not edit by hand)
((identifier) @keyword
  (#any-of? @keyword
    "abs" "all" "all-true?" "alter" "alter-value" "and" "any" "any-true?"
    "any?" "append" "apply" "arr" "as-spec" "assert" "bimap" "bit" "block"
    "block?" "bool?" "butlast" "by-key" "by-key-match" "by-key-name"
    "by-value" "cal" "ceiling" "ch" "coalesce" "combinations" "complement"
    "compose" "concat" "cond" "cons" "const" "count" "cross" "crt" "curry"
    "cycle" "datetime?" "dbg" "dec" "deep-find" "deep-find-first"
    "deep-find-paths" "deep-fold" "deep-merge" "deep-merge-at" "deep-query"
    "deep-query-first" "deep-query-fold" "deep-query-paths" "deep-transform"
    "dict" "differences" "discriminate" "dissoc" "div" "drop" "drop-until"
    "drop-while" "elements" "enumerate" "eu" "exp" "false" "filter"
    "filter-items" "filter-values" "find" "first" "flip" "floor" "fnil"
    "foldl" "foldl-strict" "foldr" "for" "frequencies" "gcd" "graph"
    "group-by" "group-consecutive" "group-consecutive-by" "has" "head"
    "head-or" "identity" "if" "ilog" "inc" "index-of" "interleave"
    "ints-from" "io" "iota" "is-array?" "iterate" "juxt" "key" "keys"
    "kv-block" "last" "lcm" "let" "linalg" "list-map" "list?" "ln" "log"
    "log10" "log2" "lookup" "lookup-across" "lookup-alts" "lookup-in"
    "lookup-or" "lookup-or-in" "lookup-path" "map" "map-as-block"
    "map-elements" "map-first" "map-keys" "map-kv" "map-second" "map-values"
    "map2" "mapcat" "match-filter-values" "match?" "max" "max-map" "max-of"
    "max-of-by" "max-of-or" "merge" "merge-all" "merge-at" "merge-intervals"
    "merge-meta" "meta" "min" "min-map" "min-of" "min-of-by" "min-of-or"
    "mod" "modinv" "monad" "mulmod" "neg?" "negate" "nil" "nil?" "non-nil?"
    "not" "nth" "nub-by" "null" "null?" "num" "number?" "or"
    "over-sliding-pairs" "pair" "pair-key-lt" "panic" "par-concat" "par-map"
    "par-max" "par-min" "par-sum" "parse-args" "parse-as" "partition"
    "partition-all" "permutations" "pos?" "pow" "powmod" "prepend" "product"
    "qsort" "quot" "random" "random-bind" "random-ret" "random-stream"
    "range" "raw-meta" "reduce" "rem" "remove" "render" "render-as" "repeat"
    "reverse" "rotate" "round" "running-max" "running-min" "running-sum"
    "scanl" "scanr" "second" "second-or" "select" "seq" "set" "set-value"
    "snoc" "sort-by" "sort-by-num" "sort-by-str" "sort-by-zdt" "sort-keys"
    "sort-nums" "sort-strs" "sort-zdts" "split-after" "split-at" "split-on"
    "split-when" "sqrt" "str" "stream-advance" "string?" "sum" "sym"
    "symbol?" "tail" "tail-or" "tails" "take" "take-until" "take-while"
    "then" "tongue" "transpose" "true" "trunc" "type-data?" "uncurry" "uniq"
    "unzip" "update" "update-first" "update-nth" "update-value"
    "update-value-or" "value" "values" "vec" "when" "window" "window-all"
    "with-keys" "with-meta" "without-meta" "zero?" "zip" "zip-apply"
    "zip-kv" "zip-with" "ℕ"))
; END GENERATED prelude-names

; Comments
(comment) @comment

; Literals
(number) @number

; Plain strings
(string) @string
(string_content) @string

; C-strings (with C-style escape processing) - entire literal including prefix
(c_string) @string
(c_string_content) @string
(c_escape_sequence) @string.escape
(c_string "c\"" @string)
(c_string "\"" @string)

; Raw strings (explicit raw, no escape processing) - entire literal including prefix
(r_string) @string
(r_string_content) @string
(r_string "r\"" @string)
(r_string "\"" @string)

; T-strings (ZDT / zoned date-time literals) - no interpolation, no escapes
(t_string) @string.special
(t_string_content) @string.special
(t_string "t\"" @string.special)
(t_string "\"" @string.special)

; S-strings (type-data literals) - opaque, no interpolation, no escapes
(s_string) @string
(s_string_content) @string

; Symbols
(symbol
  ":" @constant
  (identifier) @constant)
(symbol
  ":" @constant
  (quoted_identifier) @constant)

; String interpolation (works in all string types)
(interpolation
  "{" @punctuation.special
  "}" @punctuation.special)
(interpolation_content) @variable
(interpolation_content "." @operator)
(format_spec) @string.special

; Brace escapes in plain and raw strings
(brace_escape) @string.escape

; Anaphora (special variables)
(anaphor) @variable.special
; Outside strings the lexer reads _, _0, • and •0 as identifiers (see the
; anaphor rule in grammar.js); as names, not symbols (:_), they are anaphors
(name
  ((identifier) @variable.special
    (#match? @variable.special "^[_•][0-9]*$")))

; Operators
(operator) @operator

; A name right after a `.` is a block member, not the prelude binding of
; that name (`b.set`, `cfg.find(1)`): it overrides the prelude names above,
; as the TextMate grammar's lookbehind does
((soup
  (operator) @operator .
  [(name (identifier) @variable.member)
   (application (name (identifier) @function.call.member))
   (list_application (name (identifier) @function.call.member))
   (block_application (name (identifier) @function.call.member))])
  (#eq? @operator "."))

; Members of prelude namespaces (`dict.to-list`, `str.split`), matched as a
; whole so that a member name alone (a user's `size`) is not a keyword
; BEGIN GENERATED prelude-namespace-members
; (scripts/generate-prelude-names.js in editors/vscode; do not edit by hand)
((soup
  (name (identifier) @keyword) .
  (operator) @operator .
  [(name (identifier) @keyword.member)
   (application (name (identifier) @keyword.member))
   (list_application (name (identifier) @keyword.member))
   (block_application (name (identifier) @keyword.member))])
  (#eq? @keyword "eu")
  (#eq? @operator ".")
  (#any-of? @keyword.member
    "arch" "build" "os" "prelude" "requires"))

((soup
  (name (identifier) @keyword) .
  (operator) @operator .
  [(name (identifier) @keyword.member)
   (application (name (identifier) @keyword.member))
   (list_application (name (identifier) @keyword.member))
   (block_application (name (identifier) @keyword.member))])
  (#eq? @keyword "io")
  (#eq? @operator ".")
  (#any-of? @keyword.member
    "RANDOM_SEED" "and-then" "args" "bind" "check" "checked" "env"
    "epoch-time" "exec" "exec-with" "fail" "filter-m" "glob" "join" "ls"
    "map" "map-m" "random" "read-file" "return" "sequence" "shell"
    "shell-with" "stat" "then" "walk"))

((soup
  (name (identifier) @keyword) .
  (operator) @operator .
  [(name (identifier) @keyword.member)
   (application (name (identifier) @keyword.member))
   (list_application (name (identifier) @keyword.member))
   (block_application (name (identifier) @keyword.member))])
  (#eq? @keyword "random")
  (#eq? @operator ".")
  (#any-of? @keyword.member
    "and-then" "as-list" "bind" "choice" "eval" "exec" "filter-m" "float"
    "int" "join" "map" "map-m" "return" "run" "sample" "sequence" "shuffle"
    "split" "stream" "then"))

((soup
  (name (identifier) @keyword) .
  (operator) @operator .
  [(name (identifier) @keyword.member)
   (application (name (identifier) @keyword.member))
   (list_application (name (identifier) @keyword.member))
   (block_application (name (identifier) @keyword.member))])
  (#eq? @keyword "bit")
  (#eq? @operator ".")
  (#any-of? @keyword.member
    "and" "clz" "ctz" "not" "or" "popcount" "shl" "shr" "xor"))

((soup
  (name (identifier) @keyword) .
  (operator) @operator .
  [(name (identifier) @keyword.member)
   (application (name (identifier) @keyword.member))
   (list_application (name (identifier) @keyword.member))
   (block_application (name (identifier) @keyword.member))])
  (#eq? @keyword "ch")
  (#eq? @operator ".")
  (#any-of? @keyword.member
    "code-point" "dq" "n" "of-code-point" "t"))

((soup
  (name (identifier) @keyword) .
  (operator) @operator .
  [(name (identifier) @keyword.member)
   (application (name (identifier) @keyword.member))
   (list_application (name (identifier) @keyword.member))
   (block_application (name (identifier) @keyword.member))])
  (#eq? @keyword "str")
  (#eq? @operator ".")
  (#any-of? @keyword.member
    "base64-decode" "base64-encode" "code-points" "contains?" "dq-escape"
    "ends-with?" "extract" "extract-or" "fmt" "format" "from-code-points"
    "gt" "gte" "join" "join-on" "len" "letters" "lt" "lte" "match"
    "match-with" "matches" "matches-of" "matches-with" "matches?" "md5" "of"
    "prefix" "replace" "reverse" "sha256" "shell-escape" "split" "split-on"
    "starts-with?" "suffix" "to-lower" "to-upper" "trim"))

((soup
  (name (identifier) @keyword) .
  (operator) @operator .
  [(name (identifier) @keyword.member)
   (application (name (identifier) @keyword.member))
   (list_application (name (identifier) @keyword.member))
   (block_application (name (identifier) @keyword.member))])
  (#eq? @keyword "cal")
  (#eq? @operator ".")
  (#any-of? @keyword.member
    "datetime" "epoch" "fields" "format" "ifields" "now" "parse" "zdt"))

((soup
  (name (identifier) @keyword) .
  (operator) @operator .
  [(name (identifier) @keyword.member)
   (application (name (identifier) @keyword.member))
   (list_application (name (identifier) @keyword.member))
   (block_application (name (identifier) @keyword.member))])
  (#eq? @keyword "set")
  (#eq? @operator ".")
  (#any-of? @keyword.member
    "add" "contains?" "diff" "empty?" "from-list" "intersect" "max" "min"
    "of" "pop-max" "pop-min" "remove" "sample" "sample-raw" "size" "subset?"
    "to-list" "union"))

((soup
  (name (identifier) @keyword) .
  (operator) @operator .
  [(name (identifier) @keyword.member)
   (application (name (identifier) @keyword.member))
   (list_application (name (identifier) @keyword.member))
   (block_application (name (identifier) @keyword.member))])
  (#eq? @keyword "dict")
  (#eq? @operator ".")
  (#any-of? @keyword.member
    "assoc" "contains?" "dissoc" "empty" "empty?" "from-block" "from-list"
    "get" "get-in" "get-in-or" "get-or" "keys" "max" "merge-with"
    "merge-with-strict" "min" "of" "pop-max" "pop-min" "range" "size"
    "to-block" "to-list" "update" "update-strict" "values"))

((soup
  (name (identifier) @keyword) .
  (operator) @operator .
  [(name (identifier) @keyword.member)
   (application (name (identifier) @keyword.member))
   (list_application (name (identifier) @keyword.member))
   (block_application (name (identifier) @keyword.member))])
  (#eq? @keyword "vec")
  (#eq? @operator ".")
  (#any-of? @keyword.member
    "from-list" "len" "nth" "of" "sample" "sample-raw" "shuffle"
    "shuffle-raw" "slice" "to-list"))

((soup
  (name (identifier) @keyword) .
  (operator) @operator .
  [(name (identifier) @keyword.member)
   (application (name (identifier) @keyword.member))
   (list_application (name (identifier) @keyword.member))
   (block_application (name (identifier) @keyword.member))])
  (#eq? @keyword "arr")
  (#eq? @operator ".")
  (#any-of? @keyword.member
    "abs" "add" "argmax" "argmin" "array?" "close?" "concat" "dim" "div"
    "dot" "eye" "fill" "fold" "from-flat" "get" "get-or" "in-bounds?"
    "indices" "length" "map" "map-indexed" "matmul" "max" "min" "mul" "neg"
    "neighbours" "of" "put" "rank" "reshape" "set" "shape" "slice"
    "slice-raw" "stack" "sub" "sum" "swap" "to-list" "to-nested" "transpose"
    "unit-arrays" "unstack" "zeros"))

((soup
  (name (identifier) @keyword) .
  (operator) @operator .
  [(name (identifier) @keyword.member)
   (application (name (identifier) @keyword.member))
   (list_application (name (identifier) @keyword.member))
   (block_application (name (identifier) @keyword.member))])
  (#eq? @keyword "linalg")
  (#eq? @operator ".")
  (#any-of? @keyword.member
    "rref" "rref-tol" "solve"))

((soup
  (name (identifier) @keyword) .
  (operator) @operator .
  [(name (identifier) @keyword.member)
   (application (name (identifier) @keyword.member))
   (list_application (name (identifier) @keyword.member))
   (block_application (name (identifier) @keyword.member))])
  (#eq? @keyword "graph")
  (#eq? @operator ".")
  (#any-of? @keyword.member
    "kruskal-edges" "topo-sort" "union-find"))
; END GENERATED prelude-namespace-members

; A namespace name that is itself a member (`q.dict.to-list`) is not the
; prelude namespace, so neither it nor its member is a prelude name
((soup
  (operator) @operator .
  (name (identifier) @variable.member) .
  (operator) @operator .
  [(name (identifier) @variable.member)
   (application (name (identifier) @function.call.member))
   (list_application (name (identifier) @function.call.member))
   (block_application (name (identifier) @function.call.member))])
  (#eq? @operator "."))

; Declaration heads - property name
(declaration
  (declaration_head
    [(identifier) (quoted_identifier)] @property))

; Declaration heads - function name with parameters
(declaration
  (declaration_head
    [(identifier) (quoted_identifier)] @function
    [(parameter_list) (block_param) (list_param)]))

; Operator declarations: the operator keeps its general @operator capture;
; every operand, plain or quoted, is a parameter
(operator_declaration
  [(identifier) (quoted_identifier)] @parameter)

; Bracket-pair declaration heads — a plain or quoted name parameter
; (⟦ x ⟧:, ⟦ 'q' ⟧:); list,
; cons and nested block patterns (⟦ [{m}] ⟧:) are covered by the
; destructuring rules below (eu-jd7l4)
(declaration_head
  (bracket_expr
    [(identifier) (quoted_identifier)] @parameter))

; Function parameters — plain or quoted names (f(x, 'q'):, eu-aejhk)
(parameter_list
  [(identifier) (quoted_identifier)] @parameter)

; Juxtaposed parameters — f{x y}:, f[a, b]: and f[h : t]:
; (renamed or nested fields, f{x: px}: and f{k: {z}}:, are block_pattern_field
; nodes, covered by the destructuring rules below)
(block_param
  [(identifier) (quoted_identifier)] @parameter)
(list_param
  [(identifier) (quoted_identifier)] @parameter)

; Destructuring parameters — block pattern shorthand fields (`{x y}`) and
; renamed or nested fields (`{x: a}` binds field x
; as a; `{outer: {inner}}` destructures further): both the field name and
; a plain bound name are parameters; the list_pattern/cons_pattern rules
; below cover identifiers nested deeper.
(block_pattern
  [(identifier) (quoted_identifier)] @parameter)
(block_pattern_field
  [(identifier) (quoted_identifier)] @parameter)

; Destructuring parameters — list pattern element names
(list_pattern
  [(identifier) (quoted_identifier)] @parameter)

; Destructuring parameters — cons pattern head and tail names
(cons_pattern
  [(identifier) (quoted_identifier)] @parameter)

; Patterns as declaration heads — [a, b]:, {x y: [z]}: — at any depth: the
; names they declare, and the fields they read under another name
(block_pattern
  declares: (_) @property)
(block_pattern_field
  declares: (_) @property)
(list_pattern
  declares: (_) @property)
(cons_pattern
  declares: (_) @property)
(block_pattern_field
  reads: (_) @variable.member)

; Metadata
(metadata
  "`" @attribute)

; Keys of a metadata block: ` { doc: ... }, { {doc: ...} x: 1 } and a
; unit's leading { import: ... } block
(metadata
  (block
    (declaration
      (declaration_head
        [(identifier) (quoted_identifier)] @attribute))))
(block_metadata
  (block
    (declaration
      (declaration_head
        [(identifier) (quoted_identifier)] @attribute))))
(unit_metadata
  (block
    (declaration
      (declaration_head
        [(identifier) (quoted_identifier)] @attribute))))

; Docstrings — string-valued metadata (aliased to docstring by grammar)
(docstring) @comment.documentation

; Doc values inside block-valued declaration metadata
; Matches: ` {doc: "text", ...}
(metadata
  (block
    (declaration
      (declaration_head
        (identifier) @attribute)
      (soup
        (literal (string) @comment.documentation))))
  (#eq? @attribute "doc"))

(metadata
  (block
    (declaration
      (declaration_head
        (identifier) @attribute)
      (soup
        (literal (c_string) @comment.documentation))))
  (#eq? @attribute "doc"))

(metadata
  (block
    (declaration
      (declaration_head
        (identifier) @attribute)
      (soup
        (literal (r_string) @comment.documentation))))
  (#eq? @attribute "doc"))

; Doc values inside block-valued block metadata
; Matches: { {doc: "text", ...} x: 1 }
(block_metadata
  (block
    (declaration
      (declaration_head
        (identifier) @attribute)
      (soup
        (literal (string) @comment.documentation))))
  (#eq? @attribute "doc"))

(block_metadata
  (block
    (declaration
      (declaration_head
        (identifier) @attribute)
      (soup
        (literal (c_string) @comment.documentation))))
  (#eq? @attribute "doc"))

(block_metadata
  (block
    (declaration
      (declaration_head
        (identifier) @attribute)
      (soup
        (literal (r_string) @comment.documentation))))
  (#eq? @attribute "doc"))

; Doc values inside block-valued unit metadata
; Matches: { doc: "text", ... } at file level (bare block at top of file)
(unit_metadata
  (block
    (declaration
      (declaration_head
        (identifier) @attribute)
      (soup
        (literal (string) @comment.documentation))))
  (#eq? @attribute "doc"))

(unit_metadata
  (block
    (declaration
      (declaration_head
        (identifier) @attribute)
      (soup
        (literal (c_string) @comment.documentation))))
  (#eq? @attribute "doc"))

(unit_metadata
  (block
    (declaration
      (declaration_head
        (identifier) @attribute)
      (soup
        (literal (r_string) @comment.documentation))))
  (#eq? @attribute "doc"))

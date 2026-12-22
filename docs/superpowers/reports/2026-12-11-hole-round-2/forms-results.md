# Three forms: raw results

Generated from `cases/forms.txt` (holes, on the spike) and `cases/forms-underscore.txt`
(the same with `_`, on `master`). Each entry is the value or the first error, then the
cooked form. In the cooked forms `a` is an `_` lambda parameter and `_hN` a hole parameter.
A top-level function (p3, q4, q5) is called with `null` when rendered, so its value is of
no interest; the cooked form is what matters. The D switch covers call arguments only, not
bracket pairs (k1, k2). See the [addendum](../2026-12-13-hole-three-forms.md) for the switches.

## p1: `ns map(neg(␣))`

- today, `_` for `␣` [ran]: error[EU-EVAL-TYPE]: type mismatch: expected number, found a function — `map(neg(λ(a). a))(ns)`
- R1 [spike]: [-3,1,-4] — `map(λ(_h1). neg(_h1))(ns)`
- R2 [spike]: [-3,1,-4] — `map(λ(_h1). neg(_h1))(ns)`
- R3 = option A [spike]: [-3,1,-4] — `map(λ(_h1). neg(_h1))(ns)`
- R3 + B [spike]: [-3,1,-4] — `map(λ(_h1). neg(_h1))(ns)`
- R3 + C [spike]: [-3,1,-4] — `map(λ(_h1). neg(_h1))(ns)`
- R3 + D [spike]: [-3,1,-4] — `map(λ(_h1). neg(_h1))(ns)`

## p2: `ns map(max(␣, 0))`

- today, `_` for `␣` [ran]: warning: type mismatch calling 'map' | error[EU-EVAL-TYPE]: type mismatch: expected a prim — `map(max(λ(a). a, 0))(ns)`
- R1 [spike]: [3,0,4] — `map(λ(_h1). max(_h1, 0))(ns)`
- R2 [spike]: [3,0,4] — `map(λ(_h1). max(_h1, 0))(ns)`
- R3 = option A [spike]: [3,0,4] — `map(λ(_h1). max(_h1, 0))(ns)`
- R3 + B [spike]: [3,0,4] — `map(λ(_h1). max(_h1, 0))(ns)`
- R3 + C [spike]: [3,0,4] — `map(λ(_h1). max(_h1, 0))(ns)`
- R3 + D [spike]: [3,0,4] — `map(λ(_h1). max(_h1, 0))(ns)`

## p3: `neg(␣)`

- today, `_` for `␣` [ran]: error[EU-EVAL-TYPE]: type mismatch: expected number, found a function — `neg(λ(a). a)`
- R1 [spike]: error[EU-EVAL-TYPE]: type mismatch: expected number, found null — `λ(_h1). neg(_h1)`
- R2 [spike]: error[EU-EVAL-TYPE]: type mismatch: expected number, found null — `λ(_h1). neg(_h1)`
- R3 = option A [spike]: error[EU-EVAL-TYPE]: type mismatch: expected number, found null — `λ(_h1). neg(_h1)`
- R3 + B [spike]: error[EU-EVAL-TYPE]: type mismatch: expected number, found null — `λ(_h1). neg(_h1)`
- R3 + C [spike]: error[EU-EVAL-TYPE]: type mismatch: expected number, found null — `λ(_h1). neg(_h1)`
- R3 + D [spike]: error[EU-EVAL-TYPE]: type mismatch: expected number, found null — `λ(_h1). neg(_h1)`

## q1: `ns map(count[␣])`

- today, `_` for `␣` [ran]: warning: type mismatch calling 'map' | error: tried to call the number 1 as a function — `map(count([λ(a). a]))(ns)`
- R1 [spike]: warning: type mismatch calling 'map' | error: tail requires a list, found <function> — `map(count(λ(_h1). [_h1]))(ns)`
- R2 [spike]: warning: type mismatch calling 'map' | error: tail requires a list, found <function> — `map(count(λ(_h1). [_h1]))(ns)`
- R3 = option A [spike]: warning: type mismatch calling 'map' | error: tail requires a list, found <function> — `map(count(λ(_h1). [_h1]))(ns)`
- R3 + B [spike]: [1,1,1] — `map(λ(_h1). count([_h1]))(ns)`
- R3 + C [spike]: [1,1,1] — `map(λ(_h1). count([_h1]))(ns)`
- R3 + D [spike]: [1,1,1] — `map(λ(_h1). count([_h1]))(ns)`

## q2: `ns map(count([␣]))`

- today, `_` for `␣` [ran]: warning: type mismatch calling 'map' | error: tried to call the number 1 as a function — `map(count([λ(a). a]))(ns)`
- R1 [spike]: warning: type mismatch calling 'map' | error: tail requires a list, found <function> — `map(count(λ(_h1). [_h1]))(ns)`
- R2 [spike]: warning: type mismatch calling 'map' | error: tail requires a list, found <function> — `map(count(λ(_h1). [_h1]))(ns)`
- R3 = option A [spike]: warning: type mismatch calling 'map' | error: tail requires a list, found <function> — `map(count(λ(_h1). [_h1]))(ns)`
- R3 + B [spike]: warning: type mismatch calling 'map' | error: tail requires a list, found <function> — `map(count(λ(_h1). [_h1]))(ns)`
- R3 + C [spike]: [1,1,1] — `map(λ(_h1). count([_h1]))(ns)`
- R3 + D [spike]: [1,1,1] — `map(λ(_h1). count([_h1]))(ns)`

## q3: `ns map([␣])`

- today, `_` for `␣` [ran]: warning: type mismatch calling 'map' | error: tried to call a list as a function — `map([λ(a). a])(ns)`
- R1 [spike]: [[3],[-1],[4]] — `map(λ(_h1). [_h1])(ns)`
- R2 [spike]: [[3],[-1],[4]] — `map(λ(_h1). [_h1])(ns)`
- R3 = option A [spike]: [[3],[-1],[4]] — `map(λ(_h1). [_h1])(ns)`
- R3 + B [spike]: [[3],[-1],[4]] — `map(λ(_h1). [_h1])(ns)`
- R3 + C [spike]: error: tried to call a list as a function — `λ(_h1). map([_h1])(ns)`
- R3 + D [spike]: error: tried to call a list as a function — `λ(_h1). map([_h1])(ns)`

## q4: `count[␣]`

- today, `_` for `␣` [ran]: 1 — `count([λ(a). a])`
- R1 [spike]: error: tail requires a list, found <function> — `count(λ(_h1). [_h1])`
- R2 [spike]: error: tail requires a list, found <function> — `count(λ(_h1). [_h1])`
- R3 = option A [spike]: error: tail requires a list, found <function> — `count(λ(_h1). [_h1])`
- R3 + B [spike]: 1 — `λ(_h1). count([_h1])`
- R3 + C [spike]: 1 — `λ(_h1). count([_h1])`
- R3 + D [spike]: 1 — `λ(_h1). count([_h1])`

## q5: `count([␣])`

- today, `_` for `␣` [ran]: 1 — `count([λ(a). a])`
- R1 [spike]: error: tail requires a list, found <function> — `count(λ(_h1). [_h1])`
- R2 [spike]: error: tail requires a list, found <function> — `count(λ(_h1). [_h1])`
- R3 = option A [spike]: error: tail requires a list, found <function> — `count(λ(_h1). [_h1])`
- R3 + B [spike]: error: tail requires a list, found <function> — `count(λ(_h1). [_h1])`
- R3 + C [spike]: 1 — `λ(_h1). count([_h1])`
- R3 + D [spike]: 1 — `λ(_h1). count([_h1])`

## s1: `ns map(max-of[␣, 0])`

- today, `_` for `␣` [ran]: error[EU-EVAL-TYPE]: type mismatch: expected a primitive value, found a function — `map(max-of([λ(a). a, 0]))(ns)`
- R1 [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, 0]))(ns)`
- R2 [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, 0]))(ns)`
- R3 = option A [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, 0]))(ns)`
- R3 + B [spike]: [3,0,4] — `map(λ(_h1). max-of([_h1, 0]))(ns)`
- R3 + C [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, 0]))(ns)`
- R3 + D [spike]: [3,0,4] — `map(λ(_h1). max-of([_h1, 0]))(ns)`

## s2: `ns map(max-of([␣, 0]))`

- today, `_` for `␣` [ran]: error[EU-EVAL-TYPE]: type mismatch: expected a primitive value, found a function — `map(max-of([λ(a). a, 0]))(ns)`
- R1 [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, 0]))(ns)`
- R2 [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, 0]))(ns)`
- R3 = option A [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, 0]))(ns)`
- R3 + B [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, 0]))(ns)`
- R3 + C [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, 0]))(ns)`
- R3 + D [spike]: [3,0,4] — `map(λ(_h1). max-of([_h1, 0]))(ns)`

## s3: `nm map(coalesce[␣, 0])`

- today, `_` for `␣` [ran]: [null,2] warning: type mismatch calling 'map' — `map(coalesce([λ(a). a, 0]))(nm)`
- R1 [spike]: warning: type mismatch calling 'map' | error: head requires a list, found <function> — `map(coalesce(λ(_h1). [_h1, 0]))(nm)`
- R2 [spike]: warning: type mismatch calling 'map' | error: head requires a list, found <function> — `map(coalesce(λ(_h1). [_h1, 0]))(nm)`
- R3 = option A [spike]: warning: type mismatch calling 'map' | error: head requires a list, found <function> — `map(coalesce(λ(_h1). [_h1, 0]))(nm)`
- R3 + B [spike]: [0,2] — `map(λ(_h1). coalesce([_h1, 0]))(nm)`
- R3 + C [spike]: warning: type mismatch calling 'map' | error: head requires a list, found <function> — `map(coalesce(λ(_h1). [_h1, 0]))(nm)`
- R3 + D [spike]: [0,2] — `map(λ(_h1). coalesce([_h1, 0]))(nm)`

## s4: `nm map(coalesce([␣, 0]))`

- today, `_` for `␣` [ran]: [null,2] warning: type mismatch calling 'map' — `map(coalesce([λ(a). a, 0]))(nm)`
- R1 [spike]: warning: type mismatch calling 'map' | error: head requires a list, found <function> — `map(coalesce(λ(_h1). [_h1, 0]))(nm)`
- R2 [spike]: warning: type mismatch calling 'map' | error: head requires a list, found <function> — `map(coalesce(λ(_h1). [_h1, 0]))(nm)`
- R3 = option A [spike]: warning: type mismatch calling 'map' | error: head requires a list, found <function> — `map(coalesce(λ(_h1). [_h1, 0]))(nm)`
- R3 + B [spike]: warning: type mismatch calling 'map' | error: head requires a list, found <function> — `map(coalesce(λ(_h1). [_h1, 0]))(nm)`
- R3 + C [spike]: warning: type mismatch calling 'map' | error: head requires a list, found <function> — `map(coalesce(λ(_h1). [_h1, 0]))(nm)`
- R3 + D [spike]: [0,2] — `map(λ(_h1). coalesce([_h1, 0]))(nm)`

## s5: `ns map(max-of[␣ + 1, 0])`

- today, `_` for `␣` [ran]: error[EU-EVAL-TYPE]: type mismatch: expected a primitive value, found a function — `map(max-of([λ(a). +(a, 1), 0]))(ns)`
- R1 [spike]: error[EU-EVAL-TYPE]: type mismatch: expected a primitive value, found a function — `map(max-of([λ(_h1). +(_h1, 1), 0]))(ns)`
- R2 [spike]: error[EU-EVAL-TYPE]: type mismatch: expected a primitive value, found a function — `map(max-of([λ(_h1). +(_h1, 1), 0]))(ns)`
- R3 = option A [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [+(_h1, 1), 0]))(ns)`
- R3 + B [spike]: [4,0,5] — `map(λ(_h1). max-of([+(_h1, 1), 0]))(ns)`
- R3 + C [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [+(_h1, 1), 0]))(ns)`
- R3 + D [spike]: [4,0,5] — `map(λ(_h1). max-of([+(_h1, 1), 0]))(ns)`

## s6: `ns map(max-of[␣0, neg(␣0)])`

- today, `_` for `␣` [ran]: error[EU-EVAL-TYPE]: type mismatch: expected number, found a function — `map(max-of([λ(a). a, neg(λ(a). a)]))(ns)`
- R1 [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, λ(_h2). neg(_h2)]))(ns)`
- R2 [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, λ(_h2). neg(_h2)]))(ns)`
- R3 = option A [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, neg(_h1)]))(ns)`
- R3 + B [spike]: [3,1,4] — `map(λ(_h1). max-of([_h1, neg(_h1)]))(ns)`
- R3 + C [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, neg(_h1)]))(ns)`
- R3 + D [spike]: [3,1,4] — `map(λ(_h1). max-of([_h1, neg(_h1)]))(ns)`

## s7: `ns map(cond[␣ > 0 => :pos, :neg])`

- today, `_` for `␣` [ran]: error: expected a primitive value but found a structured value (block or list) — `map(cond([λ(a). =>(>(a, 0), :pos), :neg]))(ns)`
- R1 [spike]: error: expected a primitive value but found a structured value (block or list) — `map(cond([λ(_h1). =>(>(_h1, 0), :pos), :neg]))(ns)`
- R2 [spike]: error: expected a primitive value but found a structured value (block or list) — `map(cond([λ(_h1). =>(>(_h1, 0), :pos), :neg]))(ns)`
- R3 = option A [spike]: error: tried to call a null as a function — `map(cond(λ(_h1). [=>(>(_h1, 0), :pos), :neg]))(ns)`
- R3 + B [spike]: ["pos","neg","pos"] — `map(λ(_h1). cond([=>(>(_h1, 0), :pos), :neg]))(ns)`
- R3 + C [spike]: error: tried to call a null as a function — `map(cond(λ(_h1). [=>(>(_h1, 0), :pos), :neg]))(ns)`
- R3 + D [spike]: ["pos","neg","pos"] — `map(λ(_h1). cond([=>(>(_h1, 0), :pos), :neg]))(ns)`

## s8: `ns map(cond([␣ > 0 => :pos, :neg]))`

- today, `_` for `␣` [ran]: error: expected a primitive value but found a structured value (block or list) — `map(cond([λ(a). =>(>(a, 0), :pos), :neg]))(ns)`
- R1 [spike]: error: expected a primitive value but found a structured value (block or list) — `map(cond([λ(_h1). =>(>(_h1, 0), :pos), :neg]))(ns)`
- R2 [spike]: error: expected a primitive value but found a structured value (block or list) — `map(cond([λ(_h1). =>(>(_h1, 0), :pos), :neg]))(ns)`
- R3 = option A [spike]: error: tried to call a null as a function — `map(cond(λ(_h1). [=>(>(_h1, 0), :pos), :neg]))(ns)`
- R3 + B [spike]: error: tried to call a null as a function — `map(cond(λ(_h1). [=>(>(_h1, 0), :pos), :neg]))(ns)`
- R3 + C [spike]: error: tried to call a null as a function — `map(cond(λ(_h1). [=>(>(_h1, 0), :pos), :neg]))(ns)`
- R3 + D [spike]: ["pos","neg","pos"] — `map(λ(_h1). cond([=>(>(_h1, 0), :pos), :neg]))(ns)`

## s9: `ns map(cond[␣0 > 0 => :pos, ␣0 < 0 => :neg, :zero])`

- today, `_` for `␣` [ran]: error: expected a primitive value but found a structured value (block or list) — `map(cond([λ(a). =>(>(a, 0), :pos), λ(a). =>(<(a, 0), :neg), :zero]))(ns)`
- R1 [spike]: error: expected a primitive value but found a structured value (block or list) — `map(cond([λ(_h1). =>(>(_h1, 0), :pos), λ(_h2). =>(<(_h2, 0), :neg), :zero]))(ns)`
- R2 [spike]: error: expected a primitive value but found a structured value (block or list) — `map(cond([λ(_h1). =>(>(_h1, 0), :pos), λ(_h2). =>(<(_h2, 0), :neg), :zero]))(ns)`
- R3 = option A [spike]: error: tried to call a null as a function — `map(cond(λ(_h1). [=>(>(_h1, 0), :pos), =>(<(_h1, 0), :neg), :zero]))(ns)`
- R3 + B [spike]: ["pos","neg","pos"] — `map(λ(_h1). cond([=>(>(_h1, 0), :pos), =>(<(_h1, 0), :neg), :zero]))(ns)`
- R3 + C [spike]: error: tried to call a null as a function — `map(cond(λ(_h1). [=>(>(_h1, 0), :pos), =>(<(_h1, 0), :neg), :zero]))(ns)`
- R3 + D [spike]: ["pos","neg","pos"] — `map(λ(_h1). cond([=>(>(_h1, 0), :pos), =>(<(_h1, 0), :neg), :zero]))(ns)`

## w5: `ks map([␣0, lookup(␣0, cfg)])`

- today, `_` for `␣` [ran]: warning: type mismatch calling 'map' | error: tried to call a list as a function — `map([λ(a). a, lookup(λ(a). a, cfg)])(ks)`
- R1 [spike]: error[EU-EVAL-TYPE]: type mismatch: expected a primitive value, found a function — `map(λ(_h1). [_h1, λ(_h2). lookup(_h2, cfg)])(ks)`
- R2 [spike]: error[EU-EVAL-TYPE]: type mismatch: expected a primitive value, found a function — `map(λ(_h1). [_h1, λ(_h2). lookup(_h2, cfg)])(ks)`
- R3 = option A [spike]: [["host","h"],["port",80]] — `map(λ(_h1). [_h1, lookup(_h1, cfg)])(ks)`
- R3 + B [spike]: [["host","h"],["port",80]] — `map(λ(_h1). [_h1, lookup(_h1, cfg)])(ks)`
- R3 + C [spike]: [["host","h"],["port",80]] — `map(λ(_h1). [_h1, lookup(_h1, cfg)])(ks)`
- R3 + D [spike]: error: tried to call a list as a function — `λ(_h1). map([_h1, lookup(_h1, cfg)])(ks)`

## w6: `ks map(dict.of[[␣0, 1]])`

- today, `_` for `␣` [ran]: warning: type mismatch calling 'map' | error: invalid dict key: a function cannot be a key — `map(dict.of([[λ(a). a, 1]]))(ks)`
- R1 [spike]: warning: type mismatch calling 'map' | error: invalid dict entry: expected a [key, value]  — `map(dict.of([λ(_h1). [_h1, 1]]))(ks)`
- R2 [spike]: warning: type mismatch calling 'map' | error: invalid dict entry: expected a [key, value]  — `map(dict.of([λ(_h1). [_h1, 1]]))(ks)`
- R3 = option A [spike]: warning: type mismatch calling 'map' | error: invalid dict entry: expected a [key, value]  — `map(dict.of([λ(_h1). [_h1, 1]]))(ks)`
- R3 + B [spike]: warning: type mismatch calling 'map' | error: invalid dict entry: expected a [key, value]  — `map(dict.of([λ(_h1). [_h1, 1]]))(ks)`
- R3 + C [spike]: warning: type mismatch calling 'map' | error: invalid dict entry: expected a [key, value]  — `map(dict.of([λ(_h1). [_h1, 1]]))(ks)`
- R3 + D [spike]: warning: type mismatch calling 'map' | error: invalid dict entry: expected a [key, value]  — `map(dict.of([λ(_h1). [_h1, 1]]))(ks)`

## b1: `ns map(f{x: ␣})`

- today, `_` for `␣` [ran]: error: anonymous function parameter ('_') is out of scope = note: this error often means ' — `map(f(let x = a in { x: x }))(ns)`
- R1 [spike]: error: a hole must be part of a larger expression
- R2 [spike]: error: a hole must be part of a larger expression
- R3 = option A [spike]: error: a hole must be part of a larger expression
- R3 + B [spike]: error: a hole must be part of a larger expression
- R3 + C [spike]: error: a hole must be part of a larger expression
- R3 + D [spike]: error: a hole must be part of a larger expression

## b2: `ns map(f({x: ␣}))`

- today, `_` for `␣` [ran]: error: anonymous function parameter ('_') is out of scope = note: this error often means ' — `map(f(let x = a in { x: x }))(ns)`
- R1 [spike]: error: a hole must be part of a larger expression
- R2 [spike]: error: a hole must be part of a larger expression
- R3 = option A [spike]: error: a hole must be part of a larger expression
- R3 + B [spike]: error: a hole must be part of a larger expression
- R3 + C [spike]: error: a hole must be part of a larger expression
- R3 + D [spike]: error: a hole must be part of a larger expression

## b3: `ns map(ap{x: ␣ + 1})`

- today, `_` for `␣` [ran]: error: tried to call the number 11 as a function = note: the value called here is the resu — `map(ap(let x = λ(a). +(a, 1) in { x: x }))(ns)`
- R1 [spike]: error: tried to call the number 11 as a function = note: the value called here is the resu — `map(ap(let x = λ(_h1). +(_h1, 1) in { x: x }))(ns)`
- R2 [spike]: error: tried to call the number 11 as a function = note: the value called here is the resu — `map(ap(let x = λ(_h1). +(_h1, 1) in { x: x }))(ns)`
- R3 = option A [spike]: error: tried to call the number 11 as a function = note: the value called here is the resu — `map(ap(let x = λ(_h1). +(_h1, 1) in { x: x }))(ns)`
- R3 + B [spike]: error: tried to call the number 11 as a function = note: the value called here is the resu — `map(ap(let x = λ(_h1). +(_h1, 1) in { x: x }))(ns)`
- R3 + C [spike]: error: tried to call the number 11 as a function = note: the value called here is the resu — `map(ap(let x = λ(_h1). +(_h1, 1) in { x: x }))(ns)`
- R3 + D [spike]: error: tried to call the number 11 as a function = note: the value called here is the resu — `map(ap(let x = λ(_h1). +(_h1, 1) in { x: x }))(ns)`

## b4: `ns map(ap({x: ␣ + 1}))`

- today, `_` for `␣` [ran]: error: tried to call the number 11 as a function = note: the value called here is the resu — `map(ap(let x = λ(a). +(a, 1) in { x: x }))(ns)`
- R1 [spike]: error: tried to call the number 11 as a function = note: the value called here is the resu — `map(ap(let x = λ(_h1). +(_h1, 1) in { x: x }))(ns)`
- R2 [spike]: error: tried to call the number 11 as a function = note: the value called here is the resu — `map(ap(let x = λ(_h1). +(_h1, 1) in { x: x }))(ns)`
- R3 = option A [spike]: error: tried to call the number 11 as a function = note: the value called here is the resu — `map(ap(let x = λ(_h1). +(_h1, 1) in { x: x }))(ns)`
- R3 + B [spike]: error: tried to call the number 11 as a function = note: the value called here is the resu — `map(ap(let x = λ(_h1). +(_h1, 1) in { x: x }))(ns)`
- R3 + C [spike]: error: tried to call the number 11 as a function = note: the value called here is the resu — `map(ap(let x = λ(_h1). +(_h1, 1) in { x: x }))(ns)`
- R3 + D [spike]: error: tried to call the number 11 as a function = note: the value called here is the resu — `map(ap(let x = λ(_h1). +(_h1, 1) in { x: x }))(ns)`

## k1: `[1.5, 2.2] map(⌈ ␣ ⌉)`

- today, `_` for `␣` [ran]: error: head requires a list, found <function> — `map(⌈⌉(λ(a). [a]))([1.5, 2.2])`
- R1 [spike]: error: head requires a list, found <function> — `map(⌈⌉(λ(_h1). [_h1]))([1.5, 2.2])`
- R2 [spike]: error: head requires a list, found <function> — `map(⌈⌉(λ(_h1). [_h1]))([1.5, 2.2])`
- R3 = option A [spike]: error: head requires a list, found <function> — `map(⌈⌉(λ(_h1). [_h1]))([1.5, 2.2])`
- R3 + B [spike]: [2.0,3.0] — `map(λ(_h1). ⌈⌉([_h1]))([1.5, 2.2])`
- R3 + C [spike]: error: head requires a list, found <function> — `map(⌈⌉(λ(_h1). [_h1]))([1.5, 2.2])`
- R3 + D [spike]: error: head requires a list, found <function> — `map(⌈⌉(λ(_h1). [_h1]))([1.5, 2.2])`

## k2: `[1.5, 2.2] map(⌈ (␣ + 1) ⌉)`

- today, `_` for `␣` [ran]: error: tried to call a number as a function — `map(⌈⌉([λ(a). +(a, 1)]))([1.5, 2.2])`
- R1 [spike]: error: tried to call a number as a function — `map(⌈⌉([λ(_h1). +(_h1, 1)]))([1.5, 2.2])`
- R2 [spike]: error: head requires a list, found <function> — `map(⌈⌉(λ(_h1). [+(_h1, 1)]))([1.5, 2.2])`
- R3 = option A [spike]: error: head requires a list, found <function> — `map(⌈⌉(λ(_h1). [+(_h1, 1)]))([1.5, 2.2])`
- R3 + B [spike]: [3.0,4.0] — `map(λ(_h1). ⌈⌉([+(_h1, 1)]))([1.5, 2.2])`
- R3 + C [spike]: error: head requires a list, found <function> — `map(⌈⌉(λ(_h1). [+(_h1, 1)]))([1.5, 2.2])`
- R3 + D [spike]: error: head requires a list, found <function> — `map(⌈⌉(λ(_h1). [+(_h1, 1)]))([1.5, 2.2])`

## x1: `ns map(max-of[␣, neg(␣)])`

- today, `_` for `␣` [ran]: error[EU-EVAL-TYPE]: type mismatch: expected number, found a function — `map(max-of([λ(a). a, neg(λ(a). a)]))(ns)`
- R1 [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, λ(_h2). neg(_h2)]))(ns)`
- R2 [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, λ(_h2). neg(_h2)]))(ns)`
- R3 = option A [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1, _h2). [_h1, neg(_h2)]))(ns)`
- R3 + B [spike]: error[EU-EVAL-TYPE]: type mismatch: expected a primitive value, found a function — `map(λ(_h1, _h2). max-of([_h1, neg(_h2)]))(ns)`
- R3 + C [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1, _h2). [_h1, neg(_h2)]))(ns)`
- R3 + D [spike]: error[EU-EVAL-TYPE]: type mismatch: expected a primitive value, found a function — `map(λ(_h1, _h2). max-of([_h1, neg(_h2)]))(ns)`

## x2: `ns map(neg(sum[␣, 1]))`

- today, `_` for `␣` [ran]: error[EU-EVAL-TYPE]: type mismatch: expected number, found a function — `map(neg(sum([λ(a). a, 1])))(ns)`
- R1 [spike]: error: head requires a list, found <function> — `map(neg(sum(λ(_h1). [_h1, 1])))(ns)`
- R2 [spike]: error: head requires a list, found <function> — `map(neg(sum(λ(_h1). [_h1, 1])))(ns)`
- R3 = option A [spike]: error: head requires a list, found <function> — `map(neg(sum(λ(_h1). [_h1, 1])))(ns)`
- R3 + B [spike]: error[EU-EVAL-TYPE]: type mismatch: expected number, found a function — `map(neg(λ(_h1). sum([_h1, 1])))(ns)`
- R3 + C [spike]: error: head requires a list, found <function> — `map(neg(sum(λ(_h1). [_h1, 1])))(ns)`
- R3 + D [spike]: error[EU-EVAL-TYPE]: type mismatch: expected number, found a function — `map(neg(λ(_h1). sum([_h1, 1])))(ns)`

## x3: `ns map(sum[␣, 1] neg)`

- today, `_` for `␣` [ran]: error[EU-EVAL-TYPE]: type mismatch: expected number, found a function — `map(neg(sum([λ(a). a, 1])))(ns)`
- R1 [spike]: error: head requires a list, found <function> — `map(neg(sum(λ(_h1). [_h1, 1])))(ns)`
- R2 [spike]: error: head requires a list, found <function> — `map(neg(sum(λ(_h1). [_h1, 1])))(ns)`
- R3 = option A [spike]: error: head requires a list, found <function> — `map(neg(sum(λ(_h1). [_h1, 1])))(ns)`
- R3 + B [spike]: [-4,0,-5] — `map(λ(_h1). neg(sum([_h1, 1])))(ns)`
- R3 + C [spike]: error: head requires a list, found <function> — `map(neg(sum(λ(_h1). [_h1, 1])))(ns)`
- R3 + D [spike]: [-4,0,-5] — `map(λ(_h1). neg(sum([_h1, 1])))(ns)`

## x4: `[[1, 2]] map([␣, 0] ++ ␣)`

- today, `_` for `␣` [ran]: error[EU-EVAL-TYPE]: type mismatch: expected a primitive value, found a function — `map(λ(a, a). ++([a, 0], a))([[1, 2]])`
- R1 [spike]: error[EU-EVAL-TYPE]: type mismatch: expected a primitive value, found a function — `map(λ(_h1, _h2). ++([_h1, 0], _h2))([[1, 2]])`
- R2 [spike]: error[EU-EVAL-TYPE]: type mismatch: expected a primitive value, found a function — `map(λ(_h1, _h2). ++([_h1, 0], _h2))([[1, 2]])`
- R3 = option A [spike]: error: head requires a list, found <function> — `map(λ(_h2). ++(λ(_h1). [_h1, 0], _h2))([[1, 2]])`
- R3 + B [spike]: error: head requires a list, found <function> — `map(λ(_h2). ++(λ(_h1). [_h1, 0], _h2))([[1, 2]])`
- R3 + C [spike]: error: head requires a list, found <function> — `map(λ(_h2). ++(λ(_h1). [_h1, 0], _h2))([[1, 2]])`
- R3 + D [spike]: error: head requires a list, found <function> — `map(λ(_h2). ++(λ(_h1). [_h1, 0], _h2))([[1, 2]])`

## x5: `ns map(count[␣] + 0)`

- today, `_` for `␣` [ran]: error: tried to call the number 1 as a function = note: the value called here is the resul — `map(+(count([λ(a). a]), 0))(ns)`
- R1 [spike]: error: tail requires a list, found <function> — `map(+(count(λ(_h1). [_h1]), 0))(ns)`
- R2 [spike]: error: tail requires a list, found <function> — `map(+(count(λ(_h1). [_h1]), 0))(ns)`
- R3 = option A [spike]: error: tail requires a list, found <function> — `map(+(count(λ(_h1). [_h1]), 0))(ns)`
- R3 + B [spike]: [1,1,1] — `map(λ(_h1). +(count([_h1]), 0))(ns)`
- R3 + C [spike]: [1,1,1] — `map(λ(_h1). +(count([_h1]), 0))(ns)`
- R3 + D [spike]: [1,1,1] — `map(λ(_h1). +(count([_h1]), 0))(ns)`

## x6: `ns map(max-of[␣, 0] * 10)`

- today, `_` for `␣` [ran]: error[EU-EVAL-TYPE]: type mismatch: expected a primitive value, found a function — `map(*(max-of([λ(a). a, 0]), 10))(ns)`
- R1 [spike]: error: head requires a list, found <function> — `map(*(max-of(λ(_h1). [_h1, 0]), 10))(ns)`
- R2 [spike]: error: head requires a list, found <function> — `map(*(max-of(λ(_h1). [_h1, 0]), 10))(ns)`
- R3 = option A [spike]: error: head requires a list, found <function> — `map(*(max-of(λ(_h1). [_h1, 0]), 10))(ns)`
- R3 + B [spike]: [30,0,40] — `map(λ(_h1). *(max-of([_h1, 0]), 10))(ns)`
- R3 + C [spike]: error: head requires a list, found <function> — `map(*(max-of(λ(_h1). [_h1, 0]), 10))(ns)`
- R3 + D [spike]: [30,0,40] — `map(λ(_h1). *(max-of([_h1, 0]), 10))(ns)`

## x7: `ns map(max(␣, sum[␣, 1]))`

- today, `_` for `␣` [ran]: warning: type mismatch calling 'map' | error[EU-EVAL-TYPE]: type mismatch: expected number — `map(max(λ(a). a, sum([λ(a). a, 1])))(ns)`
- R1 [spike]: error: head requires a list, found <function> — `map(λ(_h1). max(_h1, sum(λ(_h2). [_h2, 1])))(ns)`
- R2 [spike]: error: head requires a list, found <function> — `map(λ(_h1). max(_h1, sum(λ(_h2). [_h2, 1])))(ns)`
- R3 = option A [spike]: error: head requires a list, found <function> — `map(λ(_h1). max(_h1, sum(λ(_h2). [_h2, 1])))(ns)`
- R3 + B [spike]: error[EU-EVAL-TYPE]: type mismatch: expected a primitive value, found a function — `map(λ(_h1). max(_h1, λ(_h2). sum([_h2, 1])))(ns)`
- R3 + C [spike]: error: head requires a list, found <function> — `map(λ(_h1). max(_h1, sum(λ(_h2). [_h2, 1])))(ns)`
- R3 + D [spike]: error[EU-EVAL-TYPE]: type mismatch: expected a primitive value, found a function — `map(λ(_h1). max(_h1, λ(_h2). sum([_h2, 1])))(ns)`

## x8: `ns map([␣] ++ [0])`

- today, `_` for `␣` [ran]: error: tried to call a list as a function = note: the value called here is the result of ' — `map(++([λ(a). a], [0]))(ns)`
- R1 [spike]: [[3,0],[-1,0],[4,0]] — `map(λ(_h1). ++([_h1], [0]))(ns)`
- R2 [spike]: [[3,0],[-1,0],[4,0]] — `map(λ(_h1). ++([_h1], [0]))(ns)`
- R3 = option A [spike]: error: tried to call a list as a function = note: the value called here is the result of ' — `map(++(λ(_h1). [_h1], [0]))(ns)`
- R3 + B [spike]: error: tried to call a list as a function = note: the value called here is the result of ' — `map(++(λ(_h1). [_h1], [0]))(ns)`
- R3 + C [spike]: [[3,0],[-1,0],[4,0]] — `map(λ(_h1). ++([_h1], [0]))(ns)`
- R3 + D [spike]: error: tried to call a list as a function = note: the value called here is the result of ' — `map(++(λ(_h1). [_h1], [0]))(ns)`

## x9: `ns map([␣, 0] max-of)`

- today, `_` for `␣` [ran]: error[EU-EVAL-TYPE]: type mismatch: expected a primitive value, found a function — `map(max-of([λ(a). a, 0]))(ns)`
- R1 [spike]: [3,0,4] — `map(λ(_h1). max-of([_h1, 0]))(ns)`
- R2 [spike]: [3,0,4] — `map(λ(_h1). max-of([_h1, 0]))(ns)`
- R3 = option A [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, 0]))(ns)`
- R3 + B [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, 0]))(ns)`
- R3 + C [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, 0]))(ns)`
- R3 + D [spike]: error: head requires a list, found <function> — `map(max-of(λ(_h1). [_h1, 0]))(ns)`


# Inputs that took time out of proportion to their size

Evidence for eu-29025. **Measured-verified**: release builds of `master`
at 3510162 and of the fix, each with its own compiled prelude, on one
machine (4 cores, Linux x86-64, otherwise idle), whole process, median of
three runs.

| Input | Before | After |
|---|---|---|
| `eu -e 'range(0,500) qsort(<) last'` | 1.84 s | 0.17 s |
| `eu -e 'range(0,1000) qsort(<) last'` | 8.58 s | 0.15 s |
| `eu -e 'range(0,20000) qsort(<) last'` | not run | 1.21 s |
| `eu k.json -e k1`, `k.json` a mapping of 488 KB, `{"k0": 0, "k1": 1, …}` | 4.28 s | 0.85 s |
| `eu check` of 14 `{ :io r: … }.r` blocks, each the value of the next one's bind | 2.56 s | 0.12 s |
| the same, 18 blocks | over 20 s, stopped | 0.16 s |

Start-up is about 0.1 s of each figure.

The merge in `qsort` nests `if` where the style guide asks for `cond`.
With `cond` there, `range(0,20000) qsort(<) last` takes 20,673,806 ticks
and 3,588,494 allocations, against 13,416,222 and 2,681,362.

Causes: `qsort` took the first element as its pivot, so a sorted list split
into nothing and the rest at every step; the YAML and JSON importer, and
the pass that binds names to a block's declarations, searched all the names
for each one; the type checker synthesised the value of a monadic block's
bind twice, so twice as often again at each level.

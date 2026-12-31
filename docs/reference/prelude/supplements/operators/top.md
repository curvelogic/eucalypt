Precedence decides how an expression is read where brackets are left out:
an operator with a higher number takes its operands first, so
`1 + 2 * 3` is `1 + (2 * 3)`. Among operators of equal precedence, *left*
means that `a - b - c` is `(a - b) - c`, and *right* that `a ^ b ^ c` is
`a ^ (b ^ c)`. A prefix operator goes before its operand, and a postfix
one after it.

Catenation binds more loosely than all arithmetic, comparison and logical
operators, so `x f + 1` is `x (f + 1)`. No infix operator binds more
tightly than the dot, so `xs head.name` is `xs (head.name)`. See
[Syntax Gotchas](../../appendices/syntax-gotchas.md#operator-precedence-issues).

Some operators are easily mistaken for a character on the keyboard: `∖` is
U+2216, not `\`; `∣` is U+2223, not `|`; `‖` is U+2016, not `||`.

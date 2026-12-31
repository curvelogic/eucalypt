## Your Own Operators

An operator declared without metadata is left-associative. Set its
precedence and associativity in the metadata of its declaration:

```eu
` { associates: :right precedence: :sum }
(x +++ y): x + y
```

See [Operators](../../guide/operators.md) for more.

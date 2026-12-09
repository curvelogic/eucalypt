```eu
s: set.of([1, 2, 3, 2, 1])
# s contains {1, 2, 3} (duplicates removed)
```

## Set Algebra

```eu
a: set.from-list([1, 2, 3])
b: set.from-list([2, 3, 4])
u: a set.union(b) set.to-list      //=> [1, 2, 3, 4]
i: a set.intersect(b) set.to-list  //=> [2, 3]
d: a set.diff(b) set.to-list       //=> [1]
d2: set.diff(b, a) set.to-list     //=> [1]
```

## Least and Greatest Elements

Each reads one path through the set's tree, so is O(log n), and each is
an error on an empty set.

```eu
s: set.of([5, 3, 9])
lo: s set.min                             //=> 3
hi: s set.max                             //=> 9
p: s set.pop-min                          # [3, rest]
rest: p second set.to-list                //=> [5, 9]
q: s set.pop-max first                    //=> 9
```

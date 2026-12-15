# Arrays, Vecs and Tuples

Zeru has two kinds of lists: arrays, whose length is fixed and part of
their type, and `Vec`s, which grow and shrink. Slices look into either.
Tuples group a few values of different types.

## Arrays

`Array<T, N>` holds exactly `N` values of type `T`, stored in place with
no allocation. Write the values out, or one value and a count:

```zeru
const primes: Array<i32, 4> = [2, 3, 5, 7];
const zeros: Array<u8, 1024> = [0; 1024];
var grid: Array<Array<i32, 3>, 2> = [[0; 3]; 2];
grid[1][2] = 7;
println("{} {} {}", primes[3], zeros[500], grid[1][2]); // 7 0 7
```

Indexes start at 0 and are checked: reading past the end stops the program
with `index out of bounds` and the line where it happened.

An array is plain data, so assigning it copies every element:

```zeru
const a: Array<i32, 3> = [1, 2, 3];
var b = a;
b[0] = 9;
println("{} {}", a[0], b[0]); // 1 9
```

`len()` gives the `N` of its type, and `is_empty()` whether it is 0. An array has the `Vec` methods that
read or reorder the elements without changing how many there are, from
`sum` to `sort`, listed below:

```zeru
var marks: Array<i32, 4> = [7, 3, 9, 5];
marks.sort();
println("{} {}", marks, marks.sum()); // [3, 5, 7, 9] 24
```

## Vec

`Vec<T>` is a list that grows on the heap. It is built in, so it needs no
import. Make an empty one with `Vec.new()`, write its values as
`Vec[5, 3, 8]`, or ask for `n` copies of one value with `Vec[x; n]`, where
`n` can be worked out as the program runs:

```zeru
var names = Vec.new();
names.push("ann");
names.push("bob");
const numbers = Vec[5, 3, 8];
const size: usize = 3;
const seen = Vec[false; size * size];
println("{} {} {}", names.len(), numbers[2], seen.len()); // 2 8 9
```

An empty Vec takes what it holds from the type it goes into, from
`Vec.new<str>()`, or, for a variable, from the first use that says it, as
the first `push` above. A use that needs to know before that is an error,
and a number decides at once: after `v.push(1)`, `v` holds `i32`. The same
goes for any function of a generic struct that makes one, as
`BinaryHeap.new()` or `BinaryHeap.new_min()`.

Plain brackets are always an array: `[5, 3, 8]` has a fixed length and
lives in place, `Vec[5, 3, 8]` grows on the heap. A value that owns memory,
as in `Vec[Vec.new(); n]`, is copied into each place.

The methods:

| Method | Does |
|---|---|
| `Vec.new()`, `Vec.with_capacity(n)` | an empty Vec, the second with room for `n` |
| `push(x)`, `pop()` | add at the end, take from the end (`T?`, `None` when empty) |
| `extend(other)` | add a copy of each element of the slice `other` at the end |
| `insert(i, x)` | add at index `i`, shifting later elements right |
| `remove(i)` | return element `i` and fill its place with the last element in O(1). This can change the order |
| `binary_search(x)` | first index of `x` in ascending order, or `None`, in O(log n). Also works on arrays and slices |
| `len()`, `is_empty()`, `capacity()` | sizes |
| `get(i)` | a reference to element `i`, or `None` past the end |
| `swap(i, j)`, `sort()`, `sort_by(before)`, `sort_by_key(key)`, `reverse()` | reorder in place |
| `rotate_left(n)`, `rotate_right(n)` | move every element `n` places, wrapping around |
| `dedup()` | drop each element equal to the one before it |
| `chunks(n)` | views of the elements `n` at a time, without overlapping: `[1, 2, 3, 4, 5]` gives `[1, 2], [3, 4], [5]` |
| `windows(n)` | views of every run of `n` elements, overlapping: `[1, 2, 3, 4]` gives `[1, 2], [2, 3], [3, 4]` |
| `contains(x)`, `sum()`, `product()`, `min()`, `max()` | look at the values |
| `combinations(k)`, `combinations_with_replacement(k)`, `permutations(k)` | every pick of `k` elements, each a Vec |
| `map(f)`, `filter(keep)`, `any(f)`, `all(f)` | run a [closure](closures.md#vec-methods) on each element |
| `join(sep)` | for a `Vec<str>`, a `String` of the parts with `sep` between each two |
| `clear()`, `reserve(n)`, `shrink_to_fit()` | manage the memory |
| `copy()` | a second Vec with the same elements |

```zeru
var v: Vec<i32> = Vec[5, 3, 8];
v.sort();
println("{} {} {}", v[0], v[1], v[2]); // 3 5 8
println("{} {}", v.contains(8), v.sum()); // true 16
println("{}", v.max().unwrap()); // 8
println("{}", v.binary_search(5).unwrap()); // 1
println("{}", v.remove(0)); // 3
println("{}", v); // [8, 5]
println("{}", v.get(10).is_none()); // true
```

`combinations` picks `k` elements, each at most once, kept in the order of
the list; `combinations_with_replacement` may pick one more than once;
`permutations` gives every order of `k` different elements. In
`for c in v.combinations(k)`, when the loop does not change `v`, no Vec of
every pick is made: `c` is one buffer rewritten each turn, and `c.copy()`
keeps it:

```zeru
const v: Vec<str> = Vec["A", "B", "C"];
println("{}", v.combinations(2)); // [["A", "B"], ["A", "C"], ["B", "C"]]
println("{}", v.combinations_with_replacement(2).len()); // 6
for p in v.permutations(3) {
    print("{}{}{} ", p[0], p[1], p[2]); // ABC ACB BAC BCA CAB CBA
}
println("");
```

`extend` takes a slice, so it adds from a Vec, an array or part of
either, and adds text to a String. Elements that own memory are copied, as `copy()` does:

```zeru
var v: Vec<i32> = Vec[1, 2];
const more: Array<i32, 3> = [3, 4, 5];
v.extend(&more);
v.extend(more[..1]);
println("{}", v); // [1, 2, 3, 4, 5, 3]
const words: Vec<str> = Vec["red", "green", "blue"];
println("{}", words.join(", ")); // red, green, blue
```

`println` writes a whole list, nested ones too, with any text inside in
quotes and escaped as it is written in code:

```zeru
const grid: Vec<Vec<i32>> = Vec[Vec[1, 2], Vec[3]];
const words: Vec<str> = Vec["a \"b\"", ""];
println("{} {}", grid, words); // [[1, 2], [3]] ["a \"b\"", ""]
```

Unlike an array, a `Vec` owns memory on the heap, so assigning it moves it
instead of copying it. `copy()` makes a real copy. The
[Memory](../memory/index.html) chapter explains why.

## Slices

A slice is a view into part of an array or a `Vec`, without copying
anything. `v[a..b]` takes the elements from `a` up to, not including, `b`,
and `v[a..=b]` includes `b`; either end can be left out:

```zeru
const v: Vec<i32> = Vec[10, 20, 30, 40];
const middle = v[1..3];
const tail = v[2..];
println("{} {} {}", middle.len(), middle[0], tail[1]); // 2 20 40
```

A slice has the `Vec` methods that only read: `len`, `is_empty`, `contains`, `sum`,
`product`, `min`, `max`, `windows`, `chunks`, `combinations`,
`combinations_with_replacement`, `permutations`, `map`, `filter`, `any`,
`all` and `join`:

```zeru
const v: Vec<i32> = Vec[9, 4, 7, 1];
println("{} {}", v[1..].sum(), v[..2].max().unwrap()); // 12 9
```

`&[T]` is the type of a slice. A function that takes one works with arrays
and Vecs alike: `&v` lends all of a Vec or an array as a slice.

```zeru
fn total(values: &[i32]) i32 {
    var sum = 0;
    for x in values {
        sum += x;
    }
    return sum;
}

fn main() {
    const list: Vec<i32> = Vec[1, 2, 3];
    const fixed: Array<i32, 2> = [10, 20];
    println("{} {}", total(&list), total(&fixed)); // 6 30
    println("{}", total(list[1..])); // 5
}
```

While a slice is in use, the compiler does not let its `Vec` grow or be
freed, since that could move the elements it points at.

### Slices that write

A slice reads its elements. `&var v[a..b]` makes one that may also change
them, of type `&var [T]`, from a `var` array or Vec; `&var v` lends all of
one. Besides the methods that read, it has those that move elements around
without changing how many there are: `sort`, `sort_by`, `sort_by_key`, `swap`,
`reverse`, `rotate_left` and `rotate_right`.

```zeru
fn clear(values: &var [i32]) {
    for x in values {
        x = 0;
    }
}

fn main() {
    var v: Vec<i32> = Vec[5, 1, 4, 2, 3];
    const front = &var v[..3];
    front.sort();
    println("{}", v); // [1, 4, 5, 2, 3]
    clear(&var v[3..]);
    println("{}", v); // [1, 4, 5, 0, 0]
}
```

## Tuples

A tuple groups a fixed number of values that can have different types.
Its fields are numbered:

```zeru
const person = ("ann", 30, true);
println("{} is {}", person.0, person.1); // ann is 30
const point: (i32, i32) = (3, 4);
println("{}", point.0 * point.1); // 12
println("{}", point); // (3, 4)
```

Tuples are most useful to return several values from a function. They
compare part by part: `==` when every part is equal, and `<` by the first
part that differs, so a list of tuples sorts by its first part, then its
second:

```zeru
var scores: Vec<(i32, str)> = Vec[(2, "bob"), (1, "zoe"), (2, "ann")];
scores.sort();
println("{}", scores); // [(1, "zoe"), (2, "ann"), (2, "bob")]
```

### Taking a tuple apart

Inside a function, `var` and `const` can give each part of a tuple its own
name. Types may be written after each name, and `_` leaves a part out.

```zeru
fn divide(a: i32, b: i32) (i32, i32) {
    return (a / b, a % b);
}

fn main() {
    const (quotient, remainder) = divide(17, 5);
    println("{} {}", quotient, remainder); // 3 2
    const (low: u8, high: u8) = (1, 200);
    const (_, (x, y)) = ("origin", (0.5, 2.0));
    println("{} {} {}", low + high, x, y); // 201 0.5 2.0
}
```

The names are all `var` or all `const`. Values that own memory move into
their new names.

Assigning to a tuple of places sets them all at once. The whole right side
is worked out first, so two values swap without a helper:

```zeru
var a = 1;
var b = 2;
(a, b) = (b, a);
var v: Vec<i32> = Vec[1, 2, 3];
(v[0], v[2]) = (v[2], v[0]);
println("{} {} {}", a, b, v); // 2 1 [3, 2, 1]
```

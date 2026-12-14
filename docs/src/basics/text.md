# Text

Text in Zeru is bytes, usually UTF-8. There are two types:

- `str` is a view of text that lives somewhere else: a string literal in
  the program, or part of a `String`. It cannot change.
- `String` is text the program owns and can grow.

## str

A string literal is a `str`:

```zeru
const greeting = "hello, world";
println("{} has {} bytes", greeting, greeting.len()); // hello, world has 12 bytes
```

Indexing gives a byte (`u8`), slicing gives another `str`, and `for` walks
the bytes:

```zeru
const word = "zeru";
println("{} {}", word[0] == 'z', word[1..3]); // true er
var vowels = 0;
for byte in word {
    if byte == 'e' || byte == 'u' {
        vowels += 1;
    }
}
println("{}", vowels); // 2
```

`len()` counts bytes, not letters: a letter outside ASCII, like `ñ`, takes
more than one byte.

The methods:

| Method | Gives |
|---|---|
| `len()` | the length in bytes |
| `is_empty()` | whether it has no bytes |
| `to_lowercase()`, `to_uppercase()` | a new `String` with ASCII letters converted and all other bytes unchanged |
| `trim()` | the text without spaces, tabs and line breaks around it |
| `split()` | a `Vec<str>` of the words between runs of spaces, tabs and line breaks |
| `split(sep)` | a `Vec<str>` of the parts between each `sep`, empty ones included |
| `lines()` | a `Vec<str>` of the lines, without their line breaks |
| `starts_with(t)`, `ends_with(t)` | whether the text begins or ends with `t` |
| `contains(t)` | whether `t` appears in the text |
| `find(t)` | the byte where `t` first starts, or `None` |
| `parse()` | the number the text spells as a `T!`, `T` being the number type the result goes to, `i32` when nothing says |
| `map(f)`, `filter(keep)`, `any(f)`, `all(f)` | run a [closure](closures.md#vec-methods) on each byte |

```zeru
const line = "  width = 80 ";
const parts = line.trim().split(" = ");
println("{} is {}", parts[0], parts[1]); // width is 80
const width: u16 = parts[1].parse().unwrap();
println("{}", width * 2); // 160
println("{}", "3.5".parse<f64>().unwrap() + 1.0); // 4.5
println("{}", "1x".parse().is_err()); // true
println("{}", "300".parse<u8>().unwrap_err()); // 34
```

`str` and `&[u8]` are the same type, so the [slice](sequences.md#slices)
methods that read, as `sum`, `max` and `windows`, work on text too;
`contains` is the one above, which looks for text.

`split()` with no separator is the one to read numbers or words separated
by any amount of spaces. With a separator, each one counts, so two in a
row leave an empty part between them:

```zeru
println("{}", "84283   63343".split()); // ["84283", "63343"]
println("{}", "84283   63343".split(" ")); // ["84283", "", "", "63343"]
```

The parts `split` and `lines` give are views into the original text; no
text is copied.

`join(sep)` goes the other way: on a `Vec<str>` or a slice of them, it
gives a `String` of the parts with `sep` between each two.

```zeru
const parts = "a,b,c".split(",");
println("{}", parts.join(" + ")); // a + b + c
```

`find` gives a position to slice from:

```zeru
const line = "name: Zeru";
const colon = line.find(":").unwrap();
println("{}|{}", line[..colon], line[colon + 2..]); // name|Zeru
println("{}", line.contains("Ze")); // true
```

`==` and `!=` compare text byte by byte, and `<` orders it by the first
byte that differs, a text going before those it starts:

```zeru
const answer = "yes";
println("{}", answer == "yes"); // true
println("{} {}", "apple" < "banana", "app" < "apple"); // true true
```

### Raw strings

Between backticks, a string keeps everything as written: backslashes,
quotes and line breaks. It suits paths, patterns and blocks of text:

```zeru
const path = `C:\games\save.txt`;
const block = `first line
second "quoted" line`;
println("{}", path); // C:\games\save.txt
println("{}", block.lines().len()); // 2
```

## String

`String` is text that grows. Make one empty or from a `str`, then add text
to it with `extend` or a byte with `push`:

```zeru
var s = String.from("hello");
s.extend(", ");
s.extend("world");
s.push('!');
println("{} ({} bytes)", s, s.len()); // hello, world! (13 bytes)
```

`String.remove(i)` returns byte `i` and fills the gap with the last byte
in O(1). This can change the order and break UTF-8 sequences.

```zeru
var s = String.from("abcd");
println("{}", s.remove(0)); // 97
println("{}", s); // dbc
println("{} {}", "Año".to_uppercase(), s.to_lowercase()); // AñO dbc
```

A `String` can be used wherever a `str` is expected, so every `str` method
works on it, and it can be compared, printed and passed to functions that
take `str`:

```zeru
fn shout(text: str) {
    println("{}!", text);
}

fn main() {
    const name = String.from("  ann ");
    shout(name.trim()); // ann!
    println("{}", name.starts_with("  a")); // true
}
```

Like a `Vec`, a `String` owns its memory: assigning it moves it, `copy()`
makes a second one, and it is freed when it goes out of scope. Under the
hood it is a `Vec<u8>`, so `s[i]` reads or writes a byte and `for` walks
the bytes.

Functions in the standard library that produce new text, like reading a
file, return a `String`.

A `str` taken from a `String` is a view into it, so while the view is in
use the compiler does not let the `String` change or go away:

```zeru,fails
fn main() {
    var s = String.from("abc");
    var view = s[0..2];
    s.extend("def");
    println("{}", view);
}
```

```text
Error: Cannot change 's' while 'view' still refers into it
```

The `extend` above may move the text to a bigger block of memory, which
would leave `view` pointing at freed memory, so the compiler refuses it.

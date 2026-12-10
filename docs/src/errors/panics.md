# Panics and assert

Some mistakes are bugs in the program rather than errors to handle: an
index past the end of a list, arithmetic that overflows, dividing by zero,
`unwrap()` on `None`. When one happens, the program stops at once. That is
a panic. It writes what went wrong and where to the standard error, writes
out anything still waiting to be printed, and ends the process with the
`SIGABRT` signal:

```zeru,fails
fn main() {
    const list: Vec<i32> = Vec[1, 2, 3];
    const i: usize = 5;
    println("{}", list[i]);
}
```

```text
panic at main.zr:4:19: index out of bounds
```

What panics:

| Mistake | Message |
|---|---|
| index outside an array, `Vec`, slice or text | `index out of bounds` |
| integer arithmetic that does not fit its type | `arithmetic overflow` |
| dividing by zero | `division by zero, or MIN / -1` |
| a float too big for the integer it is cast to | `float out of range for the integer type` |
| `unwrap()` on `None` | `unwrap on None` |
| `unwrap()` on an error, `unwrap_err()` on a success | `unwrap on Err`, `unwrap_err on Ok` |
| shifting by the integer's bit width or more | `shift by the operand's width or more` |
| dereferencing a null pointer | `null pointer dereference` |
| no memory left | `out of memory`, with no place in the source (exits with status 134) |
| the stack running out: calls nested too deep, as endless recursion, or locals too big for it | `stack overflow: calls nested too deep, or locals too big for the stack`, with no place in the source |
| accessing unmapped memory through a bad pointer | `invalid memory access`, with no place in the source |

## assert

`assert(condition)` panics when the condition is false. Use it to state
what must hold at a point of the program; the message shows the condition
as written:

```zeru,ignore
fn average(values: &Vec<f64>) f64 {
    assert(!values.is_empty());
    return values.sum() / values.len() as f64;
}
```

```text
panic at main.zr:2:5: assertion failed: !values.is_empty()
```

A message of your own goes after the condition, with `{}` like `println`.
Its values are only computed when the assertion fails:

```zeru,ignore
assert(balance >= 0, "balance went negative: {}", balance);
```

The message prints lists and tuples like `println` does.

```text
panic at main.zr:7:5: balance went negative: -20
```

`assert(false, ..)` always panics, so control never goes past it, and a
function may end with it where nothing sensible is left to return.

## Checks in release-fast

The build mode `--release-fast` leaves every check above out, and every
`assert` with its condition, to run as fast as possible. A bug that would
panic then does whatever the machine happens to do. See
[Build Modes](../tools/modes.md).

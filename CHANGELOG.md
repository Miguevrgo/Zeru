# Changelog

## Unreleased

### Language
- Track borrows through reference fields, improve numeric and map inference, and check named integer guards.
- Check disjoint integer guards and reuse the std name index across diagnostics.
- Fuse eligible loops with `break`, check integer guards and warn on impossible branches.
- Untyped local variables initialized to a number literal (`var n = 0;`, `var f = 0.0;`) take the type of their first constraining use, else `i32` / `f64`.
- `Array<T, N>`, `Vec<T>` and `VecDeque<T>` implement `Eq`, `Ord`, and `Hash` when `T` does; HashMap, HashSet and BinaryHeap compare by their contents with `==`.

### Std
- `BitSet` supports `&`, `|` and `^` across different sizes.
- `Vec.remove` and `String.remove` now fill the gap with the last element in O(1), changing order.
- ASCII case conversion, `binary_search`, `BitSet`, `ln`, `log`, `sin`, `cos` and `tan`.
- `println` writes stdout in 4 KiB blocks when it is not a terminal; `sort` moves elements around a hole and returns at once on sorted or reversed input.
- `combinations(k)`, `combinations_with_replacement(k)` and `permutations(k)` on Vecs, arrays and slices.
- HashSet `entries()` copies the members into a Vec.
- `VecDeque.with_capacity(n)`.
- `math::sqrt` for `f32` and `f64`, lowered to `llvm.sqrt`.
- Ring-buffer `VecDeque`, zero-value `HashSet`, faster string hashing and heap sift.
- `std.regex` supports lazy quantifiers (`*?`, `+?`, `??`, `{n,m}?`), escaped character-class endpoints, fast `^`-anchored search and capture-free `is_match`.
- Faster `fs::read_file`, in-place `File.read_line` shifting, single-probe `HashMap` insert and capacity-preserving `HashMap.clear()`.
- Tighter `T!` and data-enum layouts, faster `Heap` size-class lookup and `mremap`, and skipped drop/copy/shrink allocator calls on empty Vecs.
- A function without loops that calls itself is built as two copies calling each other, so one level of its recursion is inlined (`fib(38)` 29x faster).
- Chains of `map` and `filter` that a `for` walks or that end in `sum`, `product`, `min`, `max` or `len` run as one loop with no Vec.
- Demand-driven stdlib checking and tighter lowering reachability, static relocation codegen, deduplicated constant strings, pairwise float `simd::sum`, and short-circuit compound comparisons.

### Fixed
- `a.len()` and `a.is_empty()` on an array evaluate `a`; `x == y` on a value and an optional evaluates `x` first; an `f32` literal in parentheses keeps its value; user methods named `combinations` or `permutations` are no longer replaced by the std ones; `zeru test` shows output that is not UTF-8.
- Borrow checker tracks `&var [T]` and composite `&var` parameters, `VecExtend` loans, `Sink::Text` mutations, and promotes the exact borrowed temporary.
- `os::run` and `os::output` return `EINVAL` for an argument holding a NUL instead of cutting it; `os::random` panics when `getrandom` fails for good instead of looping.
- `os::output` reaps its child on read errors and retries `EINTR`; `term::key` retries `EINTR` and skips unlisted escape sequences; `OutStream.flush` preserves its buffer on write failure.
- Unifying two open `for`-loop counters no longer overflows the compiler stack.
- Format specifiers now work on `&String`.
- Type arguments on non-generic types (`String`, type parameters) and wrong arity on `Vec`/`Array` now report errors.
- Local module suggestions now work when compiling a file in the current directory.
- `TcpStream.connect_timeout` restores blocking mode when the connection succeeds immediately.
- `os::stdin` documentation and examples are attached to `stdin()` again.
- `Vec<String>.min()` and `.max()` now work for owning `Ord` types.
- `for x in v.filter(f)` makes its Vec when the loop changes what `f` or `v` reads through a reference.
- `zeru fmt` handles `(fn(..) T)?`, single-element tuple patterns `(x,)`, comments after `#test`, and comments inside imports, 1-tuples and closure parameters.
- `fn(...)` types now parse inside slices and nested generics.
- Tuple destructuring type errors point at the right span and no longer duplicate or cascade.
- Generic `drop` methods, `var self` methods against `self` trait bounds, nested closure captures in generic structs, and duplicate closure parameters are now rejected.
- `--emit-ir` writes the optimized IR under `--release-safe`/`--release-fast`, and failed builds no longer create an empty `build/` directory.
- Unified builtin shadowing, gated `__ZERU_SIMD_BYTES` to std, checked constant/negative array indices at compile time, and aligned `zeru test --release-fast` lowering checks with MIR.
- A constant reading one element of an array literal skipped the others' effects or crashed on rows written differently, and slices inside tuples compared as equal.

## 0.5.1 (2026-12-04)

### Language
- `for i in 0..1000` takes the type of the first use of `i` that says one, `i32` when none does.

### Std
- HashMap and HashSet `with_capacity(n)`.
- `for x in v.filter(f)` walks `v` without making a Vec when the loop cannot change what `f` reads.

### Tooling
- Warnings for imports nothing uses.
- Releases come as one `.tar.zst` with the compiler and std, and a `.tar.gz` the installer falls back to without zstd.

### Fixed
- A function called only inside the body of a generic function nothing calls was reported as never used.
- `Type.function` read without a call said the variable was undeclared and to import what was imported.

## 0.5.0 (2026-12-01)

### Language
- Closures: `fn(x) x * 2`, block bodies, capture by reference; a function's name works as one.
- `match` on text, on tuples, on integer ranges; a range match covering the whole type needs no `default`.
- Partly overlapping match arms are accepted; only fully covered ones are an error.
- `== None` / `!= None` are errors; ask with `is_none()` / `is_some()`.
- `==` and `!=` on `T?` compare with a value or another `T?`.
- `Some(x)` makes a `T?` where nothing asks for one.
- `None` beside plain branches makes the `if`/`match` a `T?`.
- A number literal branch takes the type of the other branches.
- `u8 as str` gives that one byte as text.
- `!` is a type anywhere a type goes; `()!` and `void!` are errors suggesting `!`.
- A shift amount can be any integer type.
- `v[a..=b]` slices through `b`.
- `var _ = x;` drops a value on purpose; `exit()` and `assert(false)` end control flow.
- A temporary a variable borrows lives until the end of its block.
- A field can be moved out of a temporary.
- Structs and tuples compare field by field; NaN in a field makes them unequal.
- Constants computed by functions run drops, evaluate slices, text methods, sort, parsing and `T!`.
- A constant cannot have a type with a drop or that owns memory; pointers are an error there.
- Methods of generic structs are checked only when called.
- A private method meets no bound outside its own file.
- Modules are keyed by file: import cycles through the main file and two modules with the same last name work.
- Stack overflow panics with a message when checks are on.
- `var x = Vec.new()` (or any function of a generic struct that makes one) takes its type from the first use that says it.
- A method returns references into `self` only, not into its other parameters.

### Tooling
- Built with LLVM 23 (was 21).
- An API reference, published with the book, lists every built-in type's methods and every std item.
- `zeru test` runs a `#test` block per file, each test alone; its asserts are checked in every build mode.
- `--native` builds for the processor compiling.
- `--release-fast` takes `+`, `-` and `*` as never overflowing, so loops optimize further.
- Warnings: unused, unreachable, redundant code; a `var` that never changes; a `var` parameter or `var self` that never changes (not in generic code); a cast to the type a value already has; division by zero; shorter forms (`is_empty`).
- Every error explains the lines involved and comes with a fix where one change fixes it.
- Errors recognise slips from other languages and suggest the name or import meant.
- `zeru fmt` keeps comments inside lists, calls, signatures and operator chains; wraps long generics.
- UI test snapshots keep the warnings of a build that succeeds.

### Std
- `BinaryHeap.new_min()` makes a heap that gives back its smallest value first.
- `std.term`: raw mode, cursor, clearing, `key(ms)`.
- `std.simd`: vectors as wide as the target's registers.
- `std.regex`: `compile`, then `is_match`, `find`, `find_all`, `captures`, `replace_all`; each search in linear time.
- `fs::embed_file(path)`: a file's bytes as a `str`, read while compiling, from the caller's folder.
- Vec `map`, `filter`, `any`, `all`, `sort_by`, `sort_by_key`, `extend`, `product`; slices `join`; arrays have the slice methods.
- HashMap `entries()` copies the pairs into a Vec.
- `str` has the slice methods (`sum`, `min`, `max`, `windows`, `chunks`) since it is a `&[u8]`.
- `str.is_empty()`, `len()` on arrays, `is_empty()` on arrays and slices.
- `str.parse()` reads the number type its result goes to, `i32` when nothing says; `parse<u8>()` names it.
- `format()` returns the text `print` would write.
- `str` and `String` can be HashMap and HashSet keys.
- HashMap `get`, `contains`, `remove` and HashSet `contains`, `remove` take `&K`.
- `str` has `map`, `filter`, `any`, `all`.
- Printing a list, tuple or optional quotes and escapes the text inside it.
- `fs::File.write` takes `self`, not `var self`.
- `math::div_euclid` takes integers only.
- Heap blocks are cache-line aligned, large ones on huge pages.
- `sort` and `sort_by` are about 3x faster, more with many equal values.
- `format()` and printing long text are faster.
- Printing a float from 0.03 to 2.9e17 is about 4x faster.

### Removed
- `isize`.
- `push_str`: `extend` adds text to a String.
- `parse_int`, `parse_float`: `parse()` reads every number type.

### Fixed
- A constant named as a std type parameter (`T`, `K`) was never reported unused.
- Book links to the Memory and Errors chapters were broken; book and std examples printed warnings.
- `var h = BinaryHeap.new_min()` did not take its type from its first use, as `new()` did.
- "did you mean" suggested private constants of other modules.
- An out-of-range `$N` in inline `asm` crashed in LLVM; it is now an error.
- A reference taken out of a container of references (`pop_front`, a method returning `T`) still borrowed the container.
- A constant computed by a function that matches on `s[i]` of text could not be computed.
- `!5 + x` and `-(2 + 3) == x` fixed the left number to i32 instead of taking the type of `x`.
- `id(f().unwrap())` took `T` from `f()`'s `T?` instead of the unwrapped value.
- A constant computed from one that failed was an internal compiler error.
- `sort_by` with an inconsistent comparator overflowed inside std, or never ended in release-fast.
- A function called only from a generic function no program instantiates was reported as never used.
- A `match` giving a value ignored a declared type its first arm converts to, as `str` from a `String`.
- Moving a binding reached through a reference in a tuple `match` blamed the wrong value.
- `x == v` with `x: T?` freed `v` when `T` owns memory.
- A call was taken to keep every reference it was given behind each `&var` argument, even when it keeps none.
- A work stack of references read from a parameter was rejected when a `match` reused its temporary.
- Pushing references into a `&var Vec` parameter in a loop was rejected as changing what they point into.
- `filter` on a `Vec<&T>` copied what the references point at.
- A closure's return type lost to the type a generic call's result goes into.
- `zeru fmt -` into a closed pipe was an internal compiler error.
- `f<4>()` reported chained comparisons instead of a number given as a type argument.
- A reference into a computed constant copied the whole constant while compiling.
- `==` on a struct or tuple did not say which field cannot be compared.
- An integer literal passed through nested generic calls into a non-number type reached LLVM.
- f32 literals could round to the wrong f32.
- The `&var` fix for a `for` over `zip` edited the wrong place.
- Boolean `if` simplifications preserve operator precedence.
- `fmt --check -` reports unformatted standard input.
- File metadata preserves timestamps throughout the representable nanosecond range.
- Process lookup reports permission denied for non-executable files in `PATH`.
- Matching a tuple of references freed the bound payload.
- Borrow checker accepted reads of freed memory: stores through parameters, calls linking a value to itself, drops after what they refer into, `&` arguments returned through `self`.
- False borrow errors through `&&`, closures in loops, `var self` methods with `&` arguments.
- NaN in struct and tuple `==`.
- f32 vectors claimed 8-byte alignment.
- `parse_float` rounding with more than 19 digits and with huge exponents; `parse_int` error code on non-numbers.
- `simd::min`/`max` differed between build modes.
- `reserve(usize.MAX)` did nothing; `chunks(0)`/`windows(0)` ran away in release-fast.
- `mod_euclid(MIN, -1)` panicked.
- std fds took 0-2 and leaked into child processes; `run`/`output` hung with stdout closed.
- `os::output` leaked a pipe when the program could not start.
- A directory in `PATH` hid the program; `run("")` gave the wrong error.
- `copy_file` emptied the target when the source was a directory or unsupported.
- `term::key` left parts of unlisted escape sequences.
- `UnixListener` removed the wrong file after a directory change.
- `real_path`, empty Unix paths, IPv4 leading zeros and long IPv6 groups.
- Statement `match` mixing unit and void arms; temporaries in `print`; `'a' as str`; `return Vec.new()` in a `T!`.
- Closure parameter types from a literal argument.
- A test failing through `!` now reports its error code.
- `<<=` and `>>=` in constants worked in the shift amount's type.
- An `if`/`match` value in unreachable code was typed void.
- A literal, literal arithmetic or literal branches on the left of an operator ignored the right side's type.
- A generic call with only literal arguments took `T` from a wanted `T?`.
- False borrow error removing from a map by a temporary key when values hold views.
- False borrow error extending a Vec from a temporary array whose elements hold views.
- False borrow error storing a slice of a `str` element back into its Vec.
- False borrow error from a closure that only reads a captured `&var`.
- False borrow error passing a `&var` where a `&` is wanted while looping over it.
- A constant comparing tuples or structs holding NaN disagreed with the program.
- The compiler's own `__zeru_*` functions could be called from a program.
- `zeru fmt` added a pair of parentheses around a parenthesised literal on every run.
- `for i, x in a..b` reported `i` as undeclared after its own error.
- An unreadable file was reported without its name.
- Constants built from other constants took exponential time and memory.
- A slice read the Vec's length before running its bounds.
- A constant array passed to a `var` parameter was written in read-only memory.
- `Vec[x; n]` evaluated `n` before `x`.
- `zeru fmt` moved a `{ // comment` into an earlier empty block.
- Crashes on a one-letter constant used as a `u8` and on errors inside parentheses.
- A private function could be passed as a value from another module.
- `x <<= 64` and `x /= 0` skipped the checks `x << 64` and `x / 0` get.
- A match guard followed by `->` named the wrong mistake.
- Nested `if` values in blocks took exponential time to parse.
- Thousands of warnings took quadratic time to print.
- File times after 2262 or before 1677 panicked `fs::metadata` and `fs::exists`.
- An empty entry in `PATH` was searched as `/` instead of the current directory.
- `zeru fmt` broke a long `if` value inside its arithmetic, and refused an `if` value nested in a branch.
- An unused `for` variable was reported on the sequence, without a fix.
- `&[1, 2]`, `&Vec[1, 2]` and `&Vec[x; n]` ignored the element type of the slice they were passed as.
- A literal shifted, as `(1 << n) - big`, ignored the other side's type.
- `Vec.from(..)` named the wrong type or asked for an element type; moving a borrowed loop element got a garbled label.
- A typed tuple declaration got a help with made-up names; a stray token in `#test { }` was called top level.
- A `for`, `while`, `var` or `const` as a match arm got no help.
- A value too wide for where it goes was fixed with a cast that drops its high bits.

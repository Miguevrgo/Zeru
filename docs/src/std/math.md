# math

```zeru,ignore
import std.math;
```

| Item | Gives |
|---|---|
| `PI`, `E`, `TAU` | the constants, as `f64` |
| `min(a, b)`, `max(a, b)` | the smaller or larger of two ordered values |
| `clamp(value, low, high)` | `value` held between `low` and `high` |
| `abs(n)` | `n` without its sign |
| `pow(base, exp)` | `base` to the power `exp` (a `u32`) |
| `ln(x)`, `log(x, base)` | natural logarithm or logarithm to a finite positive base other than one |
| `sin(x)`, `cos(x)`, `tan(x)` | sine, cosine and tangent of an angle in radians |
| `sqrt(x)` | the square root of `x` (`f32` or `f64`) |
| `is_power_of_two(n)` | whether `n` is 1, 2, 4, 8... |
| `div_euclid(a, b)`, `mod_euclid(a, b)` | division and remainder that never give a negative remainder |

`min`, `max` and `clamp` work for any ordered type (`T: Ord`: numbers,
text, tuples, structs and dataless enums). The rest work for any number type
the arguments share, except `div_euclid`, which takes integers only, `sqrt`, `ln`, `log`, `sin`, `cos` and `tan`,
which take `f32` or `f64`, and `is_power_of_two`, which takes a `u64`.
`div_euclid` panics when `b` is 0, and on the most negative integer of
its type divided by -1, whose quotient does not fit.

```zeru
import std.math;

println("{} {}", math::max(3, 9), math::min(2.5, 1.5)); // 9 1.5
println("{}", math::clamp(150, 0, 100)); // 100
println("{} {}", math::pow(2, 10), math::pow(1.5, 2)); // 1024 2.25
println("{} {}", math::sqrt(9.0), math::sqrt(2.0 as f32)); // 3.0 1.4142135
println("{} {}", -7 % 5, math::mod_euclid(-7, 5)); // -2 3
println("{} {}", math::ln(1.0), math::log(8.0, 2.0)); // 0.0 3.0
println("{} {} {}", math::sin(0.0), math::cos(0.0), math::tan(0.0)); // 0.0 1.0 0.0
println("{}", math::PI * 2.0 == math::TAU); // true
```

`mod_euclid` is the remainder to use for wrapping around, as a position
`-1` in a ring of 5 being `4`.

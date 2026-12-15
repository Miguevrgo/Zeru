use super::body::FnCx;
use crate::ast::{Expression, ExpressionKind};
use crate::items::ItemKind;
use crate::token::Token;
use crate::ty::IntTy;

#[derive(Clone, Copy)]
pub(super) struct Interval {
    pub low: i128,
    pub high: i128,
}

impl From<IntTy> for Interval {
    fn from(int: IntTy) -> Self {
        Self {
            low: int.min(),
            high: int.max(),
        }
    }
}

// Both inputs are sorted and disjoint, so a range can be discarded as
// soon as its upper bound is reached.
pub(super) fn intersect(mut a: &[Interval], mut b: &[Interval]) -> Vec<Interval> {
    let mut result = Vec::new();
    while let (Some(x), Some(y)) = (a.first(), b.first()) {
        let low = x.low.max(y.low);
        let high = x.high.min(y.high);
        if low <= high {
            result.push(Interval { low, high });
        }
        if x.high <= y.high {
            a = &a[1..];
        }
        if y.high <= x.high {
            b = &b[1..];
        }
    }
    result
}

fn union(mut a: Vec<Interval>, b: Vec<Interval>) -> Vec<Interval> {
    a.extend(b);
    a.sort_unstable_by_key(|r| r.low);
    a.dedup_by(|next, prev| {
        if next.low > prev.high.saturating_add(1) {
            return false;
        }
        prev.high = prev.high.max(next.high);
        true
    });
    a
}

impl FnCx<'_, '_> {
    fn literal(&mut self, expr: &Expression) -> Option<i128> {
        match &expr.kind {
            ExpressionKind::Int(n) => Some(i128::from(*n)),
            ExpressionKind::Identifier(name)
                if self.local(name).is_none() && !self.outer.iter().any(|o| o.name == *name) =>
            {
                let def = self.cx.items.lookup_value(self.scope.module, name)?;
                if self.cx.items.item(def).kind != ItemKind::Const {
                    return None;
                }
                let value = self.cx.const_value(def, expr.span);
                self.cx.types.as_int(value.ty)?;
                self.cx.eval(&value)
            }
            ExpressionKind::Prefix {
                operator: Token::Minus,
                right,
            } => {
                let ExpressionKind::Int(n) = right.kind else {
                    return None;
                };
                Some(-i128::from(n))
            }
            _ => None,
        }
    }

    // Only exact sets for a single binding can prove that a match is exhaustive.
    pub(super) fn constraint<'a>(
        &mut self,
        expr: &'a Expression,
        yes: bool,
    ) -> Option<(&'a str, Vec<Interval>)> {
        use ExpressionKind::{Identifier, Infix, Prefix};
        use Token::{And, Bang, Eq, Geq, Gt, Leq, Lt, NotEq, Or};
        if let Prefix {
            operator: Bang,
            right,
        } = &expr.kind
        {
            return self.constraint(right, !yes);
        }
        let Infix {
            left,
            operator,
            right,
        } = &expr.kind
        else {
            return None;
        };
        if matches!(operator, And | Or) {
            let (a, x) = self.constraint(left, yes)?;
            let (b, y) = self.constraint(right, yes)?;
            if a != b {
                return None;
            }
            let ranges = if (*operator == And) == yes {
                intersect(&x, &y)
            } else {
                union(x, y)
            };
            return Some((a, ranges));
        }
        let (name, n, op) = match (&left.kind, self.literal(right)) {
            (Identifier(name), Some(n)) => (name, n, operator),
            _ => {
                let Identifier(name) = &right.kind else {
                    return None;
                };
                let reversed = match operator {
                    Lt => &Gt,
                    Leq => &Geq,
                    Gt => &Lt,
                    Geq => &Leq,
                    _ => operator,
                };
                (name, self.literal(left)?, reversed)
            }
        };
        let below = |high| Interval {
            low: i128::MIN,
            high,
        };
        let above = |low| Interval {
            low,
            high: i128::MAX,
        };
        let ranges = match (op, yes) {
            (Lt, true) | (Geq, false) => vec![below(n - 1)],
            (Leq, true) | (Gt, false) => vec![below(n)],
            (Gt, true) | (Leq, false) => vec![above(n + 1)],
            (Geq, true) | (Lt, false) => vec![above(n)],
            (Eq, true) | (NotEq, false) => vec![Interval { low: n, high: n }],
            (NotEq, true) | (Eq, false) => vec![below(n - 1), above(n + 1)],
            _ => return None,
        };
        Some((name, ranges))
    }
}

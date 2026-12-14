use crate::ast::{Expression, ExpressionKind};
use crate::token::Token;

#[derive(Clone, Copy)]
pub(super) struct Interval {
    pub low: i128,
    pub high: i128,
}

impl Interval {
    pub fn intersect(self, other: Self) -> Self {
        Self {
            low: self.low.max(other.low),
            high: self.high.min(other.high),
        }
    }

    pub fn empty(self) -> bool {
        self.low > self.high
    }
}

// Only exact sets of integers can establish coverage. In particular,
// negating an equality or a conjunction can leave a hole.
pub(super) fn constraint(expr: &Expression, yes: bool) -> Option<(&str, Interval)> {
    use ExpressionKind::{Identifier, Infix, Int, Prefix};
    let Infix {
        left,
        operator,
        right,
    } = &expr.kind
    else {
        return None;
    };
    if *operator == (if yes { Token::And } else { Token::Or }) {
        let (a, x) = constraint(left, yes)?;
        let (b, y) = constraint(right, yes)?;
        return (a == b).then(|| (a, x.intersect(y)));
    }
    let Identifier(name) = &left.kind else {
        return None;
    };
    let n = match &right.kind {
        Int(n) => i128::from(*n),
        Prefix {
            operator: Token::Minus,
            right,
        } => {
            let Int(n) = right.kind else { return None };
            -i128::from(n)
        }
        _ => return None,
    };
    let (low, high) = match (operator, yes) {
        (Token::Lt, true) | (Token::Geq, false) => (i128::MIN, n - 1),
        (Token::Leq, true) | (Token::Gt, false) => (i128::MIN, n),
        (Token::Gt, true) | (Token::Leq, false) => (n + 1, i128::MAX),
        (Token::Geq, true) | (Token::Lt, false) => (n, i128::MAX),
        (Token::Eq, true) | (Token::NotEq, false) => (n, n),
        _ => return None,
    };
    Some((name, Interval { low, high }))
}

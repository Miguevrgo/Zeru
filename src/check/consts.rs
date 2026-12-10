//! Global constants, and evaluating integer expressions at compile time at
//! the width of their type, as the program would at runtime.

use crate::ast::{Expression, ExpressionKind, StatementKind};
use crate::errors::{Span, with_article};
use crate::items::DefId;
use crate::tir::{BinOp, Expr, ExprKind, UnOp};
use crate::ty::{IntTy, Ty, Types};

use super::body::FnCx;
use super::{Checker, ConstState};

impl Checker<'_> {
    /// The value of the constant `def`, checked the first time it is needed,
    /// at the type it declares.
    pub(super) fn const_value(&mut self, def: DefId, used: Span) -> Expr {
        self.note_use(def, used);
        match self.consts.get(&def) {
            Some(ConstState::Done(value)) => return value.clone(),
            Some(ConstState::Checking) => {
                let name = self.items.item(def).name.clone();
                self.error(format!("'{name}' is defined in terms of itself"), used);
                return Expr::error(used);
            }
            None => {}
        }
        self.consts.insert(def, ConstState::Checking);
        let item = self.items.item(def);
        let StatementKind::Var {
            name,
            value,
            type_annotation,
            ..
        } = &item.decl.kind
        else {
            unreachable!("a constant is a declaration")
        };
        let span = item.decl.span;
        let scope = self.scope_of(def, &[]);
        let expected = type_annotation
            .as_ref()
            .map(|spec| self.resolve_type(spec, &scope, span));
        let errors = self.errors.len();
        let mut cx = FnCx::new(self, scope, Types::VOID);
        let checked = cx.expr(value, expected);
        let mut checked = match expected {
            Some(ty) => cx.coerce_or(checked, ty, span, |want, got| {
                format!("'{name}' is declared as {want}, but its value is {got}")
            }),
            None => checked,
        };
        let locals = cx.locals.clone();
        if self.errors.len() == errors && self.owns_heap(checked.ty) {
            let held = with_article(&self.types.show(checked.ty));
            let why = match self.runs_drop(checked.ty) {
                true => "have a drop",
                false => "own memory on the heap",
            };
            self.error(
                format!(
                    "Constant '{name}' cannot hold {held}: a constant is copied wherever it is used, so nothing in its type can {why}"
                ),
                span,
            )
            .help("make it a function that returns a new value, or a const inside the function that uses it");
            checked = Expr::error(span);
        } else if !is_constant(value) && self.errors.len() == errors {
            checked = match self.run_constant(&checked, locals, name, span) {
                Some(value) => value,
                None => Expr::error(span),
            };
        }
        self.consts.insert(def, ConstState::Done(checked.clone()));
        checked
    }

    /// The length a constant integer expression gives an array; None
    /// after reporting one that is not constant or does not fit.
    pub(super) fn length(&mut self, expr: &Expr) -> Option<u64> {
        match self.types.as_int(expr.ty).and(self.eval(expr)) {
            Some(value) => self.fitting_length(value, expr.span),
            None => {
                if expr.ty != Types::ERROR {
                    self.error("An array length must be a constant integer", expr.span);
                }
                None
            }
        }
    }

    /// `value` as an array length, which LLVM holds in 32 bits; None after
    /// reporting one outside that.
    pub(super) fn fitting_length(&mut self, value: i128, span: Span) -> Option<u64> {
        let len = u32::try_from(value).ok().map(u64::from);
        if len.is_none() {
            self.error(
                format!("An array length goes from 0 to {}, not {value}", u32::MAX),
                span,
            );
        }
        len
    }

    /// The integer an expression always has, if it is made of constants and
    /// stays within its type; a bool counts as 0 or 1.
    pub(super) fn eval(&self, expr: &Expr) -> Option<i128> {
        let int = self.types.as_int(expr.ty);
        let value = match &expr.kind {
            ExprKind::Int(value) => *value,
            ExprKind::Bool(value) => i128::from(*value),
            ExprKind::Unary(UnOp::Neg, operand) => self.eval(operand)?.checked_neg()?,
            ExprKind::Unary(UnOp::Not, operand) if expr.ty == Types::BOOL => {
                1 - self.eval(operand)?
            }
            ExprKind::Unary(UnOp::Not, operand) => wrap(!self.eval(operand)?, int?),
            ExprKind::Binary(op, left, right) => {
                arith(*op, self.eval(left)?, self.eval(right)?, int)?
            }
            ExprKind::Cast(operand) if self.types.as_int(operand.ty).is_some() => {
                wrap(self.eval(operand)?, int?)
            }
            _ => return None,
        };
        int.is_none_or(|int| int.contains(value)).then_some(value)
    }
}

/// `value` as an integer of type `int` holds it: its low bits, read with
/// that type's sign.
pub(super) fn wrap(value: i128, int: IntTy) -> i128 {
    let bits = int.bits();
    let low = value & ((1 << bits) - 1);
    if int.signed() && low >> (bits - 1) == 1 {
        low - (1 << bits)
    } else {
        low
    }
}

/// `l op r` on integers of type `int`, or on bools without one; none when it
/// overflows, divides by zero, shifts by the width or more, or is no such
/// operation.
pub(super) fn arith(op: BinOp, l: i128, r: i128, int: Option<IntTy>) -> Option<i128> {
    let shift = || int.filter(|int| (0..i128::from(int.bits())).contains(&r));
    Some(match op {
        BinOp::Add => l.checked_add(r)?,
        BinOp::Sub => l.checked_sub(r)?,
        BinOp::Mul => l.checked_mul(r)?,
        BinOp::Div => l.checked_div(r)?,
        BinOp::Rem => l.checked_rem(r)?,
        BinOp::AddWrap => wrap(l.wrapping_add(r), int?),
        BinOp::SubWrap => wrap(l.wrapping_sub(r), int?),
        BinOp::MulWrap => wrap(l.wrapping_mul(r), int?),
        BinOp::BitAnd => l & r,
        BinOp::BitOr => l | r,
        BinOp::BitXor => l ^ r,
        BinOp::Shl => wrap(l << r, shift()?),
        BinOp::Shr => shift().map(|_| l >> r)?,
        _ => return None,
    })
}

impl FnCx<'_, '_> {
    /// Report a constant shift by at least the integer type's bit width.
    pub(super) fn check_shift(&mut self, ty: Ty, right: &Expr, span: Span) {
        if let Some(int) = self.cx.types.as_int(ty)
            && let Some(amount) = self.cx.eval(right)
            && !(0..i128::from(int.bits())).contains(&amount)
        {
            let shown = self.ty(ty);
            self.error(
                format!("Shift by {amount} is out of range for {shown}"),
                span,
            );
        }
    }

    /// Report arithmetic on constants whose result its type cannot hold, a
    /// constant division by zero, and a constant shift by at least the width.
    pub(super) fn check_constant(&mut self, expr: &Expr) {
        let Some(int) = self.cx.types.as_int(expr.ty) else {
            return;
        };
        let shown = self.ty(expr.ty);
        match &expr.kind {
            ExprKind::Binary(BinOp::Shl | BinOp::Shr, _, right) => {
                self.check_shift(expr.ty, right, expr.span);
            }
            ExprKind::Binary(
                op @ (BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Rem),
                left,
                right,
            ) => {
                let Some(r) = self.cx.eval(right) else {
                    return;
                };
                let l = self.cx.eval(left);
                if matches!(op, BinOp::Div | BinOp::Rem) && r == 0 {
                    match l {
                        Some(_) => {
                            self.error("Division by zero in a constant expression", expr.span)
                        }
                        None => self.warn("This divides by zero, so it always panics", expr.span),
                    };
                    return;
                }
                let Some(l) = l else {
                    return;
                };
                let result = match op {
                    BinOp::Rem if !int.contains(l / r) => None,
                    _ => arith(*op, l, r, Some(int)),
                };
                self.report_overflow(result, int, &shown, expr.span);
            }
            ExprKind::Unary(UnOp::Neg, operand) => {
                if let Some(value) = self.cx.eval(operand) {
                    self.report_overflow(value.checked_neg(), int, &shown, expr.span);
                }
            }
            _ => {}
        }
    }

    fn report_overflow(&mut self, result: Option<i128>, int: IntTy, shown: &str, span: Span) {
        match result {
            Some(value) if !int.contains(value) => {
                self.error(format!("Constant {value} does not fit in {shown}"), span);
            }
            None => {
                self.error(format!("Constant expression overflows {shown}"), span);
            }
            Some(_) => {}
        }
    }
}

/// Whether a global constant is written out: literals, another constant, or
/// arrays and tuples of them. Anything computed is run, so that a constant
/// holds its value and not the expressions of those it is made from.
fn is_constant(expr: &Expression) -> bool {
    let literal =
        |expr: &Expression| matches!(expr.kind, ExpressionKind::Int(_) | ExpressionKind::Float(_));
    match &expr.kind {
        ExpressionKind::Boolean(_)
        | ExpressionKind::StringLit(_)
        | ExpressionKind::Identifier(_) => true,
        ExpressionKind::Prefix { right: inner, .. } => literal(inner),
        ExpressionKind::ArrayRepeat { value: inner, .. } => is_constant(inner),
        ExpressionKind::ArrayLiteral(items) | ExpressionKind::Tuple(items) => {
            items.iter().all(is_constant)
        }
        _ => literal(expr),
    }
}

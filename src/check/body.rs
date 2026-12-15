//! Checking one function instance: its locals and scopes, whether control
//! can reach each point, and its statements.

use crate::ast::{Expression, ExpressionKind, Names, Statement, StatementKind};
use crate::errors::{Span, ZeruError};
use crate::items::{DefId, ModuleId};
use crate::tir::{
    self, BinOp, Block, Builtin, Expr, ExprKind, FnId, LocalId, Place, Stmt, StmtKind, UnOp,
    Unpack, Walk,
};
use crate::token::Token;
use crate::ty::{Ty, TyKind, Types};

use super::infer::{DeferredCall, Var};
use super::interval::{Interval, constraint, intersect};
use super::{Checker, Receiver, Scope};

/// One function being checked. `diverges` says that
/// control cannot reach the point being checked, since every path to it
/// returned, broke out or went on; `breaks` says, for each loop around,
/// whether a `break` leaves it; `borrowed` marks the locals a reference was
/// taken into.
pub(super) struct FnCx<'c, 'a> {
    pub(super) cx: &'c mut Checker<'a>,
    pub(super) scope: Scope,
    pub(super) ret: Ty,
    pub(super) in_instance: bool,
    pub(super) locals: Vec<tir::Local>,
    fixed: Vec<Option<Fixed>>,
    borrowed: Vec<bool>,
    read: Vec<bool>,
    changed: Vec<bool>,
    pub(super) declared: Vec<Span>,
    names: Vec<(String, LocalId)>,
    marks: Vec<usize>,
    pub(super) diverges: bool,
    breaks: Vec<bool>,
    bounds: Vec<(LocalId, Vec<Interval>)>,
    pub(super) vars: Vec<Var>,
    pub(super) deferred: Vec<DeferredCall>,
    pub(super) outer: Vec<Outer>,
    pub(super) captures: Vec<Captured>,
    pub(super) infer_ret: bool,
    pub(super) in_closure: bool,
    pub(super) own_name: Option<String>,
    /// The expression statement being checked, whose value nothing uses.
    pub(super) statement: Option<Span>,
    pub(super) errors_before: usize,
}

/// A variable of the code around a closure, which its body may capture:
/// its name, type, why it cannot change if it cannot, and where it is
/// declared.
#[derive(Clone)]
pub(super) struct Outer {
    pub(super) name: String,
    pub(super) ty: Ty,
    pub(super) fixed: Option<Fixed>,
    pub(super) declared: Span,
}

/// What a closure's body captured: the variable, and where the body first
/// changes it, if it does, which takes a `&var` to it rather than a `&`.
pub(super) struct Captured {
    pub(super) outer: Outer,
    pub(super) changed: Option<Span>,
}

pub(super) fn check_function(cx: &mut Checker, def: DefId, args: &[Ty]) -> tir::Function {
    let item = cx.items.item(def);
    let StatementKind::Function { params, body, .. } = &item.decl.kind else {
        unreachable!("an instance is a function")
    };
    let span = item.decl.span;
    let name = item.name.clone();
    let symbol = match args {
        [] => name.clone(),
        _ => format!(
            "{name}<{}>",
            args.iter()
                .map(|&a| cx.types.show(a))
                .collect::<Vec<_>>()
                .join(", ")
        ),
    };
    let sig = cx.sig(def).expect("a function has a signature");
    let param_tys = cx.types.subst_all(&sig.params, args);
    let ret = cx.types.subst(sig.ret, args);
    for &ty in param_tys.iter().chain([&ret]) {
        cx.note_types_in(ty, span);
    }
    let errors_before = cx.errors.len();

    let scope = cx.scope_of(def, args);
    let mut fx = FnCx::new(cx, scope, ret);
    fx.in_instance = !args.is_empty();
    fx.enter();
    let params: Vec<LocalId> = params
        .iter()
        .zip(&param_tys)
        .map(|(param, &ty)| {
            let receiver = param.name == "self" && sig.receiver != Receiver::None;
            let local = fx.declare(&param.name, ty, param.mutable, receiver, span);
            if !param.mutable {
                fx.fix(local, Fixed::Param);
            }
            local
        })
        .collect();
    let mut body_block = fx.block(body);
    let at = body.last().map_or(span, |stmt| stmt.span);
    let what = format!("Function '{name}'");
    let also = ", or end it with a return after this";
    if let Some(error) = fx.end_body(&mut body_block, span, &what, at, also) {
        error.label("it can end after this");
    }
    fx.settle_locals(&mut body_block);
    fx.warn_unread(params.len());
    fx.warn_unchanged(params.len());
    let drop = item.owner.is_some() && name.ends_with("::drop");
    if sig.generics.is_empty() {
        fx.warn_unchanged_params(&params, span, drop);
    }
    let locals = std::mem::take(&mut fx.locals);

    if !args.is_empty() {
        let id = fx.cx.instances[&(def, args.to_vec())];
        let origin = fx.cx.queued[id.0 as usize].from;
        let shown = match symbol.len() > 120 {
            true => format!("{}...", &symbol[..120]),
            false => symbol.clone(),
        };
        for error in &mut fx.cx.errors[errors_before..] {
            error
                .notes
                .push((format!("in '{shown}', instantiated here"), origin));
        }
    }
    tir::Function {
        symbol,
        params,
        method: sig.receiver != Receiver::None,
        ret,
        locals,
        body: body_block,
        span,
        captures: Vec::new(),
    }
}

impl<'c, 'a> FnCx<'c, 'a> {
    pub(super) fn new(cx: &'c mut Checker<'a>, scope: Scope, ret: Ty) -> Self {
        let errors_before = cx.errors.len();
        Self {
            cx,
            scope,
            ret,
            in_instance: false,
            locals: Vec::new(),
            fixed: Vec::new(),
            borrowed: Vec::new(),
            read: Vec::new(),
            changed: Vec::new(),
            declared: Vec::new(),
            names: Vec::new(),
            marks: Vec::new(),
            diverges: false,
            breaks: Vec::new(),
            bounds: Vec::new(),
            vars: Vec::new(),
            deferred: Vec::new(),
            outer: Vec::new(),
            captures: Vec::new(),
            infer_ret: false,
            in_closure: false,
            own_name: None,
            statement: None,
            errors_before,
        }
    }

    pub(super) fn fix(&mut self, id: LocalId, why: Fixed) {
        self.fixed[id.0 as usize] = Some(why);
    }

    pub(super) fn resolve_type(&mut self, spec: &crate::ast::TypeSpec, span: Span) -> Ty {
        let scope = self.scope.clone();
        self.cx.resolve_type(spec, &scope, span)
    }

    pub(super) fn ty(&mut self, ty: Ty) -> String {
        let ty = self.resolve(ty);
        let ty = self.literal_default(ty).unwrap_or(ty);
        self.cx.types.show(ty)
    }

    pub(super) fn error(&mut self, message: impl Into<String>, span: Span) -> &mut ZeruError {
        self.cx.error(message, span)
    }

    pub(super) fn warn(&mut self, message: impl Into<String>, span: Span) -> &mut ZeruError {
        self.cx.warn(message, span)
    }

    /// End `block`, a whole body at `span`: with `Ok` when it returns `!`,
    /// or, when it must return a value and can reach its end, with the
    /// error at `at` that `what` can finish without one, its help ending
    /// with `also`.
    pub(super) fn end_body(
        &mut self,
        block: &mut Block,
        span: Span,
        what: &str,
        at: Span,
        also: &str,
    ) -> Option<&mut ZeruError> {
        let ret = self.ret;
        if self.diverges || ret == Types::VOID {
            return None;
        }
        if self.cx.types.is_unit_result(ret) {
            let ok = self.unit_ok(ret, span);
            let kind = StmtKind::Return(Some(ok));
            block.stmts.push(Stmt { kind, span });
            return None;
        }
        let shown = self.cx.types.show(ret);
        let help = format!(
            "return {} on every path{also}",
            crate::errors::with_article(&shown)
        );
        Some(
            self.error(format!("{what} can finish without returning a value"), at)
                .help(help),
        )
    }

    /// Note that local `id` may change: a closure writes it, or its address
    /// leaves as a raw pointer or a number.
    pub(super) fn note_changed(&mut self, id: LocalId) {
        self.changed[id.0 as usize] = true;
    }

    /// Warn about each `var` statement after the first `params` locals
    /// whose names never change: they could be `const`. A name that starts
    /// with `_` is left alone.
    pub(super) fn warn_unchanged(&mut self, params: usize) {
        let mut statements: Vec<(Span, bool)> = Vec::new();
        for at in params..self.locals.len() {
            let name = &self.locals[at].name;
            if name.is_empty() || name.starts_with('_') || self.fixed[at].is_some() {
                continue;
            }
            let declared = self.declared[at];
            match statements.iter_mut().find(|(span, _)| *span == declared) {
                Some((_, changed)) => *changed |= self.changed[at],
                None => statements.push((declared, self.changed[at])),
            }
        }
        for (declared, changed) in statements {
            if changed || !self.cx.sources.text(declared).starts_with("var ") {
                continue;
            }
            let keyword = Span::new(declared.start, declared.start + 3);
            self.warn("This var never changes; declare it with const", keyword)
                .help("write const, so that a var marks what does change")
                .fix(keyword, "const");
        }
    }

    /// Warn about each `var` parameter, `var self` too, of the function
    /// declared at `span` that never changes, but the `self` of a `drop`.
    fn warn_unchanged_params(&mut self, params: &[LocalId], span: Span, drop: bool) {
        let text = self.cx.sources.text(span);
        let head = &text[..text.find('{').unwrap_or(text.len())];
        for &local in params {
            let at = local.0 as usize;
            let name = &self.locals[at].name;
            if self.fixed[at].is_some() || self.changed[at] || name.starts_with('_') {
                continue;
            }
            let written = format!("var {name}");
            let ends =
                |at: usize| !head[at..].starts_with(|c: char| c.is_alphanumeric() || c == '_');
            let Some(offset) = head
                .match_indices(&written)
                .map(|(offset, _)| offset)
                .find(|&offset| ends(offset + written.len()))
            else {
                continue;
            };
            let (message, help) = match name.as_str() {
                "self" if drop => continue,
                "self" => (
                    "This method never changes self; take self",
                    "write self, so that var self marks a method that changes it",
                ),
                _ => (
                    "This parameter never changes; drop var",
                    "drop var, so that var marks what does change",
                ),
            };
            let start = span.start + offset;
            self.warn(message, Span::new(start, start + 3))
                .help(help)
                .fix(Span::new(start, start + 4), "");
        }
    }

    /// Warn about each variable after the first `params` locals that is
    /// never read. A name that starts with `_` is left alone.
    pub(super) fn warn_unread(&mut self, params: usize) {
        for at in params..self.locals.len() {
            let name = &self.locals[at].name;
            if self.read[at] || name.is_empty() || name.starts_with('_') {
                continue;
            }
            let declared = self.declared[at];
            let named = self.cx.sources.word_in(declared, name);
            let message = format!("Variable '{name}' is never read");
            let help = match self.cx.runs_drop(self.locals[at].ty) {
                true => format!(
                    "'{name}' runs its drop at the end of the scope; if it is kept for that, name it '_{name}'"
                ),
                false => format!("remove it, or name it '_{name}' to keep it unread"),
            };
            let warning = self.warn(message, named.unwrap_or(declared)).help(help);
            if let Some(at) = named {
                warning.fix(Span::new(at.start, at.start), "_");
            }
        }
    }

    pub(super) fn enter(&mut self) {
        self.marks.push(self.names.len());
    }

    pub(super) fn leave(&mut self) {
        let mark = self.marks.pop().expect("scopes are balanced");
        self.names.truncate(mark);
    }

    /// A new local, which later statements see by `name`, declared at
    /// `span`. A `view` is a pointer into another place and owns nothing.
    pub(super) fn declare(
        &mut self,
        name: &str,
        ty: Ty,
        mutable: bool,
        view: bool,
        span: Span,
    ) -> LocalId {
        if super::closure::holds_closure(&self.cx.types, ty) {
            let shown = self.cx.types.show(ty);
            self.error(format!("A closure cannot be kept inside {shown}"), span)
                .help("keep each closure in a variable of its own, or pass it as an argument");
        }
        let id = LocalId(self.locals.len() as u32);
        self.locals.push(tir::Local {
            name: name.to_string(),
            ty,
            view,
        });
        self.fixed.push((!mutable).then_some(Fixed::Const));
        self.borrowed.push(false);
        self.read.push(false);
        self.changed.push(false);
        self.declared.push(span);
        self.names.push((name.to_string(), id));
        id
    }

    /// A reference into `place` is taken, so a `match` binding it starts
    /// from must be a view of the scrutinee.
    pub(super) fn note_borrow(&mut self, place: &Place) {
        if let Some(local) = place.root() {
            self.borrowed[local.0 as usize] = true;
        }
    }

    /// Decide, once its arm is checked, whether `binding` views the
    /// `scrutinee` or holds a copy: a copy of a value that owns no memory
    /// and is never borrowed reads the same, and lets the arm change the
    /// scrutinee. With `take`, the bindings take their values out of a
    /// temporary scrutinee, which is gone after the `match`.
    pub(super) fn settle_binding(&mut self, binding: LocalId, scrutinee: &Place, take: bool) {
        let ty = self.local_ty(binding);
        let view = !take && (self.borrowed[binding.0 as usize] || self.cx.owns_heap(ty));
        self.locals[binding.0 as usize].view = view;
        if view {
            self.note_borrow(scrutinee);
        }
    }

    /// The variables a closure written here may capture, the nearest last.
    pub(super) fn visible(&mut self) -> Vec<Outer> {
        let mut visible = self.outer.clone();
        for (name, id) in self.names.clone() {
            if name.is_empty() {
                continue;
            }
            visible.push(Outer {
                name,
                ty: self.local_ty(id),
                fixed: self.fixed[id.0 as usize],
                declared: self.declared[id.0 as usize],
            });
        }
        visible
    }

    /// The variable `name` of the code around this closure, captured the
    /// first time it is used, and its type.
    pub(super) fn capture(&mut self, name: &str) -> Option<(u32, Ty)> {
        if let Some(at) = self.captures.iter().position(|c| c.outer.name == name) {
            return Some((at as u32, self.captures[at].outer.ty));
        }
        let outer = self.outer.iter().rev().find(|o| o.name == name)?.clone();
        if self.cx.types.contains_var(outer.ty) {
            self.error(
                format!("Cannot tell what '{name}' holds yet, and this closure uses it"),
                outer.declared,
            )
            .help("add to it before the closure, or give the variable a type");
            return Some((0, Types::ERROR));
        }
        let ty = outer.ty;
        self.captures.push(Captured {
            outer,
            changed: None,
        });
        Some((self.captures.len() as u32 - 1, ty))
    }

    /// The place and type of the variable `name`, its own or captured.
    pub(super) fn variable(&mut self, name: &str) -> Option<(Place, Ty)> {
        if let Some(local) = self.local(name) {
            self.note_read(local);
            return Some((Place::Local(local), self.local_ty(local)));
        }
        let (at, ty) = self.capture(name)?;
        Some((Place::Capture(at), ty))
    }

    pub(super) fn local(&self, name: &str) -> Option<LocalId> {
        self.names
            .iter()
            .rev()
            .find(|(local, _)| local == name)
            .map(|(_, id)| *id)
    }

    pub(super) fn note_read(&mut self, id: LocalId) {
        self.read[id.0 as usize] = true;
    }

    /// Whether local `id` is a view, so writing it writes what it views.
    pub(super) fn is_view(&self, id: LocalId) -> bool {
        self.locals[id.0 as usize].view
    }

    /// Whether local `id` is an element a `for` walks, or a view of one.
    pub(super) fn is_element(&self, id: LocalId) -> bool {
        self.is_view(id) || matches!(self.fixed[id.0 as usize], Some(Fixed::Element(_)))
    }

    pub(super) fn local_ty(&mut self, id: LocalId) -> Ty {
        self.resolve(self.locals[id.0 as usize].ty)
    }

    fn local_name(&self, id: LocalId) -> &str {
        &self.locals[id.0 as usize].name
    }

    pub(super) fn local_names(&self) -> Vec<String> {
        self.names.iter().map(|(name, _)| name.clone()).collect()
    }

    /// `expr` is given away by value: to a variable, a call, a field, a
    /// collection or the caller. What `Some(..)` wraps is given away with it.
    /// A temporary gives its value up and is then not dropped. A local is
    /// moved, and the borrow checker sees that it is not used again; so is a
    /// field of a temporary. Any other value inside a field, an element, a
    /// view or behind a pointer cannot be moved out at all, since what holds
    /// it would keep a second owner of it.
    pub(super) fn consume(&mut self, expr: &mut Expr) {
        let ty = self.resolve(expr.ty);
        if !self.cx.owns_heap(ty) {
            if !self.open_counter(ty)
                && matches!(&expr.kind, ExprKind::Read(place) if !matches!(place, Place::Temp(_)))
            {
                self.open(ty, expr.span);
            }
            return;
        }
        match &mut expr.kind {
            ExprKind::Some(value) | ExprKind::Ok(value) => return self.consume(value),
            ExprKind::Read(Place::Temp(value)) => {
                let value = std::mem::replace(value.as_mut(), Expr::error(expr.span));
                *expr = value;
                return;
            }
            ExprKind::Read(Place::Local(local)) if self.locals[local.0 as usize].view => {
                let name = self.local_name(*local).to_string();
                let message = format!("Cannot move '{name}', which is borrowed");
                let why = match self.fixed[local.0 as usize] {
                    Some(Fixed::Binding) => {
                        "a match only lends the parts of a variable or of what a reference points at; to take them, match a value made for the match, as a call's result"
                    }
                    Some(Fixed::Element(_)) => "each element stays in the list the loop walks",
                    _ => "it only views a value owned elsewhere, which keeps it",
                };
                self.cannot_move(message, why, expr, false);
                return;
            }
            ExprKind::Read(Place::Local(_)) => {}
            ExprKind::Read(Place::Capture(at)) => {
                let name = self.captures[*at as usize].outer.name.clone();
                let message = format!("Cannot move '{name}' out of the code around this closure");
                self.cannot_move(message, "the closure only borrows it", expr, false);
                return;
            }
            ExprKind::Read(place @ Place::Field(..)) if self.field_of_temporary(place) => {}
            ExprKind::Read(place @ (Place::Field(..) | Place::Index(..) | Place::Deref(_))) => {
                let replaceable = matches!(place.base(), Place::Local(local)
                    if self.fixed[local.0 as usize].is_none() && !self.locals[local.0 as usize].view);
                if matches!(place.base(), Place::Temp(_))
                    && let Place::Field(base, _) = &*place
                    && let Some(TyKind::Adt(def, _)) =
                        self.place_ty(base).map(|ty| self.cx.types.kind(ty).clone())
                {
                    let name = self.cx.items.item(def).name.clone();
                    let message = format!(
                        "Cannot move a field out of a temporary '{name}', which has a drop"
                    );
                    let why = format!("'{name}' has a drop, which still needs the whole value");
                    self.cannot_move(message, &why, expr, replaceable);
                    return;
                }
                let message = "Cannot move a value out of a field, an element or a pointer";
                let why = "what holds it would be left without it";
                self.cannot_move(message.to_string(), why, expr, replaceable);
                return;
            }
            _ => return,
        }
        let ExprKind::Read(place) = std::mem::replace(&mut expr.kind, ExprKind::Void) else {
            unreachable!()
        };
        expr.kind = ExprKind::Move(place);
    }

    /// Report that `expr` cannot be moved, suggesting a copy of it when the
    /// value can be copied, and `replace` when it is `replaceable` or
    /// cannot be copied.
    fn cannot_move(&mut self, message: String, why: &str, expr: &Expr, replaceable: bool) {
        let copyable = !self.cx.runs_drop(expr.ty);
        let text = self.cx.sources.text(expr.span).to_string();
        let error = self.error(message, expr.span).label(why);
        match copyable {
            true if replaceable => error
                .help(format!("move a copy of it instead, or take it out with replace(&var {text}, new value)"))
                .fix(expr.span, format!("{text}.copy()")),
            true => error.help("move a copy of it instead").fix(expr.span, format!("{text}.copy()")),
            false => error.help(
                "it runs a drop, so it cannot be copied; take it out with replace(&var place, new value)",
            ),
        };
    }

    /// Whether `place` is a field, or a field of one, of a temporary value,
    /// with no `drop` of its own on the way.
    fn field_of_temporary(&mut self, place: &Place) -> bool {
        let Place::Field(base, _) = place else {
            return false;
        };
        let custom = match self.place_ty(base).map(|ty| self.cx.types.kind(ty).clone()) {
            Some(TyKind::Adt(def, _)) => self.cx.items.method(def, "drop").is_some(),
            _ => false,
        };
        !custom && (matches!(**base, Place::Temp(_)) || self.field_of_temporary(base))
    }

    /// Whether `value` of type `actual` can go where `target` is wanted, and
    /// the expression that puts it there: unchanged, retyped between pointer
    /// kinds, or wrapped in `Some` or `Ok`.
    pub(super) fn coerce(&mut self, mut value: Expr, target: Ty) -> Result<Expr, Expr> {
        let types = &self.cx.types;
        if value.ty == target || types.is_error(value.ty) || types.is_error(target) {
            return Ok(value);
        }
        if value.ty == Types::STRING && target == Types::STR {
            return Ok(self.view(value));
        }
        if value.ty == Types::STR && *types.kind(target) == TyKind::Ref(Types::STRING) {
            let span = value.span;
            let function = self.cx.prelude_fn("__zeru_borrowed_string");
            let shown = self.mk(ExprKind::Call(function, vec![value]), Types::STRING, span);
            return Ok(self.address(Place::Temp(Box::new(shown)), Types::STRING, false, span));
        }
        if let (TyKind::Slice(wanted), TyKind::Ref(held) | TyKind::RefMut(held))
        | (TyKind::SliceMut(wanted), TyKind::RefMut(held)) =
            (types.kind(target).clone(), types.kind(value.ty).clone())
            && let TyKind::Vec(elem) | TyKind::Array(elem, _) = *types.kind(held)
            && self.fits(wanted, elem, false)
        {
            let (span, ty) = (value.span, value.ty);
            let address = match value.kind {
                ExprKind::AddressOf(_) => value,
                _ => self.mk(ExprKind::AddressOf(Place::Deref(Box::new(value))), ty, span),
            };
            let target = self.resolve(target);
            let kind = self.cx.types.kind(target).clone();
            return Ok(self.whole(address, kind, span));
        }
        if self.fits(target, value.ty, false) {
            value.ty = self.resolve(target);
            return Ok(value);
        }
        let target = self.resolve(target);
        let (inner, wrap): (Ty, fn(Box<Expr>) -> ExprKind) = match *self.cx.types.kind(target) {
            TyKind::Optional(inner) => (inner, ExprKind::Some),
            TyKind::Result(inner) => (inner, ExprKind::Ok),
            _ => return Err(value),
        };
        let value = self.coerce(value, inner)?;
        let span = value.span;
        Ok(Expr {
            kind: wrap(Box::new(value)),
            ty: target,
            span,
        })
    }

    /// `coerce`, reporting `message(target, actual)` when it cannot.
    pub(super) fn coerce_or(
        &mut self,
        value: Expr,
        target: Ty,
        span: Span,
        message: impl FnOnce(&str, &str) -> String,
    ) -> Expr {
        match self.coerce(value, target) {
            Ok(value) => value,
            Err(value) => {
                self.mismatch(&value, target, span, message);
                value
            }
        }
    }

    /// Report that `value` is not the `target` it should be, at the value
    /// itself when `span` holds it, with the conversion that fixes it.
    pub(super) fn mismatch(
        &mut self,
        value: &Expr,
        target: Ty,
        span: Span,
        message: impl FnOnce(&str, &str) -> String,
    ) -> &mut ZeruError {
        let (want, got) = (self.ty(target), self.ty(value.ty));
        let inside = span.start <= value.span.start && value.span.end <= span.end;
        let at = match inside && value.span.start < value.span.end {
            true => value.span,
            false => span,
        };
        let conversion = self.conversion(value, target);
        let error = self
            .error(message(&want, &got), at)
            .label(format!("this is {got}"));
        if let Some((help, fix)) = conversion {
            error.help(help);
            if let Some(fix) = fix {
                error.fix(value.span, fix);
            }
        }
        error
    }

    /// How to turn `value` into a `target`, and the code to write in its
    /// place.
    fn conversion(&mut self, value: &Expr, target: Ty) -> Option<(&'static str, Option<String>)> {
        let (got, target) = (self.resolve(value.ty), self.resolve(target));
        let text = self.cx.sources.text(value.span).to_string();
        let cast = match &value.kind {
            ExprKind::Cast(inner) if text.contains(" as ") => {
                Some(operand(self.cx.sources.text(inner.span)))
            }
            _ => None,
        };
        let operand = operand(&text);
        let shown = self.ty(target);
        let owns = self.cx.owns_heap(target);
        let types = &self.cx.types;
        let int = |ty| types.as_int(ty).is_some();
        let literal = matches!(
            value.kind,
            ExprKind::Int(_) | ExprKind::Float(_) | ExprKind::Bool(_)
        );
        Some(
            match (types.kind(got).clone(), types.kind(target).clone()) {
                _ if literal && (types.is_number(target) || target == Types::BOOL) => return None,
                _ if matches!((types.as_int(got), types.as_int(target)),
                    (Some(from), Some(to)) if to.bits() < from.bits()) =>
                {
                    (
                        "convert it with as, which keeps only the low bits, or give what it goes into a wider type",
                        None,
                    )
                }
                _ if types.is_number(got) && types.is_number(target) => (
                    "convert it with as",
                    Some(format!("{} as {shown}", cast.unwrap_or(operand))),
                ),
                (TyKind::Optional(inner), _) if inner == target => (
                    "take the value out: .unwrap() stops the program when there is none, and ? passes the None on",
                    Some(format!("{operand}.unwrap()")),
                ),
                (TyKind::Result(inner), _) if inner == target => (
                    "take the value out: .unwrap() stops the program on an error, and ! passes the error on",
                    Some(format!("{operand}.unwrap()")),
                ),
                (_, TyKind::Ref(inner)) if inner == got => {
                    ("pass a reference to it", Some(format!("&{text}")))
                }
                (_, TyKind::RefMut(inner)) if inner == got => (
                    "pass a reference through which it can change",
                    Some(format!("&var {text}")),
                ),
                (TyKind::Ref(a), TyKind::RefMut(b)) if a == b && text.starts_with('&') => (
                    "lend it with &var, so that it can change",
                    Some(format!("&var {}", text[1..].trim_start())),
                ),
                (TyKind::Ref(a), TyKind::RefMut(b)) if a == b => (
                    "a & reference only reads; get a &var reference where this one comes from",
                    None,
                ),
                (
                    TyKind::Ref(inner) | TyKind::RefMut(inner),
                    TyKind::Slice(_) | TyKind::SliceMut(_),
                ) if inner == target && text.starts_with('&') => {
                    let lent = text.trim_start_matches('&').trim_start_matches("var ");
                    (
                        "a slice is a reference already; drop the &",
                        Some(lent.to_string()),
                    )
                }
                (TyKind::Ref(inner) | TyKind::RefMut(inner), _) if inner == target && owns => (
                    "copy the value it refers to",
                    Some(format!("{operand}.copy()")),
                ),
                (TyKind::Ref(inner) | TyKind::RefMut(inner), _) if inner == target => {
                    ("read the value it refers to", Some(format!("*{operand}")))
                }
                _ if got == Types::STR && target == Types::STRING => {
                    ("make a String of it", Some(format!("String.from({text})")))
                }
                _ if int(got) && target == Types::BOOL => {
                    ("compare it to get a bool", Some(format!("{operand} != 0")))
                }
                _ if target == Types::U8
                    && text.starts_with('"')
                    && matches!(&value.kind, ExprKind::Str(b) if b.len() == 1) =>
                {
                    (
                        "a character is written in single quotes",
                        Some(format!("'{}'", &text[1..text.len() - 1])),
                    )
                }
                _ => return None,
            },
        )
    }

    /// Report a write into `place` when the local it belongs to is not
    /// declared `var`. Behind a pointer the storage is the pointee's, which a
    /// `*T` or `&var T` may write and a `&T` may not.
    pub(super) fn require_mutable(&mut self, place: &Place, ast: &Expression, span: Span) {
        match self.constant_written(place, ast) {
            Some(name) => {
                let decl = self
                    .cx
                    .items
                    .lookup_value(self.scope.module, &name)
                    .map(|def| {
                        self.cx
                            .sources
                            .first_line(self.cx.items.item(def).decl.span)
                    });
                let error = self.error(format!("Cannot modify constant '{name}'"), span);
                error.help(
                    "a const never changes; keep the value in a var inside the function instead",
                );
                if let Some(decl) = decl {
                    error.note("declared here", decl);
                }
            }
            None => self.require_var_root(place, span),
        }
    }

    /// Report a write to `local` when it cannot be assigned, saying why,
    /// with the change to its declaration that lets it be when there is one.
    pub(super) fn require_var(&mut self, local: LocalId, span: Span) {
        let Some(why) = self.fixed[local.0 as usize] else {
            self.changed[local.0 as usize] = true;
            return;
        };
        let name = self.local_name(local).to_string();
        let declared = self.declared[local.0 as usize];
        self.fixed_error(name, why, declared, span);
    }

    /// Report a write at `span` to `name`, declared at `declared`, which
    /// cannot change because of `why`.
    fn fixed_error(&mut self, name: String, why: Fixed, declared: Span, span: Span) {
        let sources = self.cx.sources;
        let text = sources.text(declared);
        let (message, help, fix) = match why {
            Fixed::Const => (
                format!("Cannot change '{name}', which is declared with const"),
                "declare it with var to change it".to_string(),
                text.starts_with("const")
                    .then(|| (Span::new(declared.start, declared.start + 5), "var".to_string())),
            ),
            Fixed::Param => (
                format!("Cannot change the parameter '{name}'"),
                format!("declare it as var {name} to change it"),
                sources.word_in(declared, &name).map(|named| (Span::new(named.start, named.start), "var ".to_string())),
            ),
            Fixed::Lent => (
                format!("Cannot change '{name}': a closure only borrows what it is given"),
                format!("change a copy of it, as in var own = {name}.copy();"),
                None,
            ),
            Fixed::Counter => (
                format!("Cannot change the loop counter '{name}'"),
                "count with a var of your own and while, to change it as it goes".to_string(),
                None,
            ),
            Fixed::Element(sequence) => {
                let at = |offset| Span::new(sequence.start + offset, sequence.start + offset);
                (
                    format!("Cannot change '{name}', which reads each element"),
                    "walk the sequence with &var to change its elements".to_string(),
                    match sources.text(sequence).strip_prefix('&') {
                        Some(rest) if !rest.starts_with("var ") => Some((at(1), "var ".to_string())),
                        Some(_) => None,
                        None => Some((at(0), "&var ".to_string())),
                    },
                )
            }
            Fixed::Key => (
                format!("Cannot change the key '{name}'"),
                "a key of a map or set is fixed, since where it is kept depends on its value; remove it and insert the new one".to_string(),
                None,
            ),
            Fixed::Binding => (
                format!("Cannot change '{name}', which this match arm binds"),
                "assign a whole new value to what the match looks at instead".to_string(),
                None,
            ),
        };
        let error = self.error(message, span).help(help);
        if let Some((at, written)) = fix {
            error.fix(at, written);
        }
    }

    fn require_var_root(&mut self, place: &Place, span: Span) {
        match place {
            Place::Local(local) => self.require_var(*local, span),
            Place::Index(base, _) => match self.place_ty(base).map(|ty| self.cx.types.kind(ty)) {
                Some(TyKind::Slice(_)) => {
                    self.error(
                        "Cannot write through a slice, which may point at read-only memory",
                        span,
                    );
                }
                Some(TyKind::SliceMut(_)) => {}
                _ => self.require_var_root(base, span),
            },
            Place::Field(base, _) => self.require_var_root(base, span),
            Place::Deref(pointer) => {
                if matches!(self.cx.types.kind(pointer.ty), TyKind::Ref(_)) {
                    let lent = match &pointer.kind {
                        ExprKind::Read(Place::Local(local)) => self.ampersand_of(*local),
                        _ => None,
                    };
                    let error = self.error("Cannot write through a '&' reference", span);
                    error.label("this changes what a & reference points at");
                    if let Some((name, at)) = lent {
                        error
                            .note(format!("'{name}' is a & reference, which only reads"), at)
                            .help(format!(
                                "make '{name}' a &var reference, which may change it"
                            ))
                            .fix(Span::new(at.end, at.end), "var ");
                    }
                }
            }
            Place::Temp(_) => {}
            Place::Capture(at) => {
                let captured = &mut self.captures[*at as usize];
                captured.changed.get_or_insert(span);
                if let Some(why) = captured.outer.fixed {
                    let (name, declared) = (captured.outer.name.clone(), captured.outer.declared);
                    self.fixed_error(name, why, declared, span);
                }
            }
        }
    }

    /// The name of `local` and the `&` that makes it a reference where it
    /// is declared, as in `var r = &v;` or `r: &T`.
    fn ampersand_of(&self, local: LocalId) -> Option<(String, Span)> {
        if matches!(self.fixed[local.0 as usize], Some(Fixed::Element(_))) {
            return None;
        }
        let name = self.local_name(local);
        let declared = self.declared[local.0 as usize];
        let sources = self.cx.sources;
        let named = sources.word_in(declared, name)?;
        let after = Span::new(named.end, declared.end);
        let at = sources.text(after).find('&')?;
        let rest = &sources.text(after)[at + 1..];
        if rest.starts_with("var ") {
            return None;
        }
        Some((
            name.to_string(),
            Span::new(after.start + at, after.start + at + 1),
        ))
    }

    /// A block, warning at the first statement control cannot reach.
    pub(super) fn block(&mut self, statements: &[Statement]) -> Block {
        self.enter();
        let bounds = self.bounds.len();
        let reached = !self.diverges;
        let mut warned = false;
        let mut stmts = Vec::new();
        for statement in statements {
            if reached && self.diverges && !warned {
                self.warn("This code is never reached", statement.span);
                warned = true;
            }
            stmts.extend(self.stmt(statement));
        }
        self.bounds.truncate(bounds);
        self.leave();
        Block { stmts }
    }

    fn refine(&mut self, condition: &Expression, yes: bool) {
        let Some((name, range)) = constraint(condition, yes) else {
            return;
        };
        let Some(id) = self.local(name) else { return };
        let ty = self.local_ty(id);
        let Some(int) = self.cx.types.as_int(ty) else {
            return;
        };
        let domain = [Interval::from(int)];
        let known = self
            .bounds
            .iter()
            .rev()
            .find(|(local, _)| *local == id)
            .map_or(&domain[..], |(_, prior)| prior.as_slice());
        let narrowed = intersect(known, &range);
        if narrowed.is_empty() {
            if yes {
                self.warn("This condition is always false", condition.span);
            }
        } else if self.fixed[id.0 as usize].is_some() {
            self.bounds.push((id, narrowed));
        }
    }

    fn branch(&mut self, statement: &Statement) -> Block {
        match &statement.kind {
            StatementKind::Block(statements) => self.block(statements),
            _ => self.block(std::slice::from_ref(statement)),
        }
    }

    fn stmt(&mut self, statement: &Statement) -> Option<Stmt> {
        let span = statement.span;
        let kind = match &statement.kind {
            StatementKind::Var {
                name,
                is_const,
                value,
                type_annotation,
                ..
            } => {
                let expected = match type_annotation {
                    Some(spec) => Some(self.resolve_type(spec, span)),
                    None if name != "_" => self.open_type(value),
                    None => None,
                };
                let checked = match &value.kind {
                    ExpressionKind::Closure(closure) => {
                        self.closure(closure, None, value.span, Some(name.clone()))
                    }
                    _ => self.value(value, expected),
                };
                if name == "_" {
                    return Some(Stmt {
                        kind: StmtKind::Expr(checked),
                        span,
                    });
                }
                let ty = expected.unwrap_or(checked.ty);
                let mut value = self.coerce_or(checked, ty, span, |want, got| {
                    format!("'{name}' is declared as {want}, but its value is {got}")
                });
                self.consume(&mut value);
                self.cx.note_types_in(ty, span);
                let local = self.declare(name, ty, !is_const, false, span);
                StmtKind::Let(local, value)
            }
            StatementKind::VarTuple {
                names,
                is_const,
                value,
            } => {
                self.named_once(names, span);
                let mut flat = Vec::new();
                let hints: Vec<Option<Ty>> = names
                    .iter()
                    .map(|names| self.resolve_name_types(names, span, &mut flat))
                    .collect();
                let mut value = self.unpacked(value, hints);
                self.consume(&mut value);
                self.cx.note_types_in(value.ty, span);
                let target = self.declare_names(names, flat, value.ty, !is_const, span);
                let kind = ExprKind::Unpack {
                    target,
                    value: Box::new(value),
                };
                StmtKind::Expr(self.mk(kind, Types::VOID, span))
            }
            StatementKind::Return(value) => {
                let infer = std::mem::take(&mut self.infer_ret);
                if infer && value.is_none() {
                    self.ret = Types::VOID;
                }
                let value = value.as_ref().map(|value| {
                    let checked = self.expr(value, (!infer).then_some(self.ret));
                    if infer {
                        self.ret = checked.ty;
                    }
                    let ret = self.ret;
                    let what = if self.in_closure {
                        "closure"
                    } else {
                        "function"
                    };
                    let mut value = self.coerce_or(checked, ret, span, |want, got| {
                        format!("This {what} returns {want}, but this value is {got}")
                    });
                    self.consume(&mut value);
                    value
                });
                self.diverges = true;
                let ret = self.ret;
                if value.is_none() && self.cx.types.is_unit_result(ret) {
                    self.error("A ! function returns early with 'return Ok();'", span);
                } else if value.is_none() && ret != Types::VOID {
                    let want = self.ty(ret);
                    self.error(
                        format!("This function returns {want}, but this return gives no value"),
                        span,
                    );
                }
                StmtKind::Return(value)
            }
            StatementKind::Block(statements) => StmtKind::Block(self.block(statements)),
            StatementKind::If {
                condition,
                then_branch,
                else_branch,
            } => {
                let cond = self.condition(condition, "If condition must be boolean, got ");
                let before = self.diverges;
                let mark = self.bounds.len();
                self.refine(condition, true);
                let then = self.branch(then_branch);
                let then_leaves = std::mem::replace(&mut self.diverges, before);
                self.bounds.truncate(mark);
                if then_leaves || else_branch.is_some() {
                    self.refine(condition, false);
                }
                let otherwise = else_branch.as_ref().map(|branch| self.branch(branch));
                if !then_leaves {
                    self.bounds.truncate(mark);
                }
                self.diverges = before || (then_leaves && otherwise.is_some() && self.diverges);
                StmtKind::If {
                    cond,
                    then,
                    otherwise,
                }
            }
            StatementKind::While { cond, body } => {
                let forever = matches!(cond.kind, ExpressionKind::Boolean(true));
                let cond = self.condition(cond, "While condition must be boolean, got ");
                let (body, broke) = self.loop_body(|this| this.branch(body));
                self.diverges |= forever && !broke;
                StmtKind::While { cond, body }
            }
            StatementKind::ForIn {
                index,
                variable,
                iterable,
                body,
            } => self.for_in(index.as_deref(), variable, iterable, body, span),
            StatementKind::Break | StatementKind::Continue => {
                let breaking = matches!(statement.kind, StatementKind::Break);
                let Some(breaks) = self.breaks.last_mut() else {
                    let word = if breaking { "break" } else { "continue" };
                    self.error(format!("'{word}' is only allowed inside a loop"), span)
                        .help("to leave a function early, write return");
                    return None;
                };
                *breaks |= breaking;
                self.diverges = true;
                if breaking {
                    StmtKind::Break
                } else {
                    StmtKind::Continue
                }
            }
            StatementKind::Expression(expr) => {
                let outer = self.statement.replace(expr.span);
                let value = self.expr(expr, None);
                self.statement = outer;
                if matches!(self.cx.types.kind(value.ty), TyKind::Result(..)) {
                    let fallible = matches!(self.cx.types.kind(self.ret), TyKind::Result(..));
                    let end = Span::new(expr.span.end, expr.span.end);
                    let error =
                        self.error("This result is ignored, and with it any error", expr.span);
                    match fallible {
                        true => error.help("pass its error on with !").fix(end, "!"),
                        false => error
                            .help("stop the program on an error with .unwrap(), or keep it in a variable")
                            .fix(end, ".unwrap()"),
                    };
                } else if value.ty != Types::VOID
                    && !self.cx.types.is_error(value.ty)
                    && !self.cx.types.is_unit(value.ty)
                    && matches!(
                        expr.kind,
                        ExpressionKind::Call { .. } | ExpressionKind::Try { .. }
                    )
                {
                    let start = Span::new(expr.span.start, expr.span.start);
                    self.warn("The value this call returns is never used", expr.span)
                        .help("use it, or drop it on purpose")
                        .fix(start, "var _ = ");
                }
                StmtKind::Expr(value)
            }
            StatementKind::Function { name, .. } => {
                self.error(
                    format!("A function cannot be declared inside another, and '{name}' is in one"),
                    span,
                )
                .help(format!(
                    "move it out of this function, or make it a closure kept in a variable: const {name} = fn(..) T {{ .. }};"
                ));
                self.declare(name, Types::ERROR, false, false, span);
                return None;
            }
            StatementKind::Struct { .. }
            | StatementKind::Enum { .. }
            | StatementKind::Trait { .. }
            | StatementKind::Import { .. } => {
                self.error(
                    "A declaration inside a function body is not supported",
                    span,
                );
                return None;
            }
        };
        Some(Stmt { kind, span })
    }

    /// A condition, which must be a bool: `message` says what it is for.
    /// One written `x = 2` is taken for the comparison it most likely is.
    pub(super) fn condition(&mut self, condition: &Expression, message: &str) -> Expr {
        let cond = self.expr(condition, Some(Types::BOOL));
        if cond.ty != Types::BOOL && !self.cx.types.is_error(cond.ty) {
            let sources = self.cx.sources;
            let equals = match &condition.kind {
                ExpressionKind::Assign {
                    target,
                    operator: Token::Assign,
                    value,
                } => {
                    let between = Span::new(target.span.end, value.span.start);
                    sources
                        .text(between)
                        .find('=')
                        .map(|at| Span::new(between.start + at, between.start + at + 1))
                }
                _ => None,
            };
            let error = self.mismatch(&cond, Types::BOOL, condition.span, |_, got| {
                format!("{message}{got}")
            });
            if let Some(at) = equals {
                error
                    .label("this assigns, and gives nothing")
                    .help("to compare, write ==")
                    .fix(at, "==");
            }
        }
        cond
    }

    /// `for i in a..b` counts; `for x in v` reads each element of an array,
    /// a Vec or a str, viewing one that owns memory rather than copying it;
    /// `for x in &var v` lets each be written through `x`; `for i, x in v`
    /// also counts each element's index in `i`; `for (a, b) in v` takes each
    /// element apart, and `for (x, y) in zip(xs, ys)` walks two at once.
    /// The loop is written at `span`.
    fn for_in(
        &mut self,
        index: Option<&str>,
        variable: &Names,
        iterable: &Expression,
        body: &Statement,
        span: Span,
    ) -> StmtKind {
        if let ExpressionKind::Range {
            start,
            end,
            inclusive,
        } = &iterable.kind
        {
            if index.is_some() {
                self.error(
                    "A range counts already; write 'for i in a..b'",
                    iterable.span,
                );
            }
            let int = |e: &Expression| match &e.kind {
                ExpressionKind::Prefix {
                    operator: Token::Minus,
                    right,
                } => matches!(right.kind, ExpressionKind::Int(_)),
                kind => matches!(kind, ExpressionKind::Int(_)),
            };
            let counter = (int(start) && int(end)).then(|| self.counter_var(iterable.span));
            let (start, end) = self.operands(start, end, counter);
            if self.literal_default(start.ty) == Some(Types::I32)
                && self.literal_default(end.ty) == Some(Types::I32)
            {
                self.fits(start.ty, end.ty, true);
            }
            let (a, b) = (self.resolve(start.ty), self.resolve(end.ty));
            let ty = match (a, b) {
                (a, b) if self.cx.types.is_error(a) || self.cx.types.is_error(b) => Types::ERROR,
                (a, b) if a == b && Some(a) == counter => a,
                (a, b)
                    if a == b
                        && (self.cx.types.as_int(a).is_some()
                            || self.literal_default(a) == Some(Types::I32)) =>
                {
                    a
                }
                (a, b) => {
                    let (a, b) = (self.ty(a), self.ty(b));
                    self.error(
                        format!("A range counts between two integers of one type, not {a} and {b}"),
                        iterable.span,
                    );
                    Types::ERROR
                }
            };
            let name = match variable {
                Names::One(name, _) => name.as_str(),
                Names::Skip => "",
                Names::Tuple(_) => {
                    self.error("A range gives one number at a time", iterable.span);
                    ""
                }
            };
            self.enter();
            let head = Span::new(span.start, iterable.span.end);
            if let Some(index) = index {
                self.declare(index, Types::ERROR, false, false, head);
            }
            let var = self.declare(name, ty, false, false, head);
            self.fix(var, Fixed::Counter);
            let (body, _) = self.loop_body(|this| this.branch(body));
            self.leave();
            return StmtKind::ForRange {
                var,
                start,
                end,
                inclusive: *inclusive,
                body,
            };
        }
        if let Names::Tuple(names) = variable {
            self.named_once(names, iterable.span);
        }
        let sequences = match (&iterable.kind, variable) {
            (
                ExpressionKind::Call {
                    function,
                    arguments,
                    ..
                },
                Names::Tuple(names),
            ) if self.is_zip(function) && arguments.len() == 2 && names.len() == 2 => {
                arguments.iter().zip(names).collect()
            }
            (ExpressionKind::Call { function, .. }, _) if self.is_zip(function) => {
                self.error(
                    "zip walks two sequences side by side: for (a, b) in zip(xs, ys)",
                    iterable.span,
                );
                return StmtKind::Block(Block { stmts: Vec::new() });
            }
            _ => vec![(iterable, variable)],
        };
        let sequences: Vec<_> = sequences
            .into_iter()
            .map(|(iterable, names)| (self.sequence(iterable), names.clone(), iterable.span))
            .collect();
        self.enter();
        let head = Span::new(span.start, iterable.span.end);
        let index = index.map(|index| {
            let local = self.declare(index, Types::USIZE, false, false, head);
            self.fix(local, Fixed::Counter);
            local
        });
        let walks: Vec<Walk> = sequences
            .into_iter()
            .map(|((seq, item, writable, walked), names, sequence)| {
                let names = match walked {
                    Walked::Set => Names::Tuple(vec![names, Names::Skip]),
                    _ => names,
                };
                let view = writable || self.cx.owns_heap(item);
                let (var, unpack) = match &names {
                    Names::One(..) | Names::Skip if walked == Walked::Map && writable => {
                        self.error(
                            "A map's keys cannot change; write for (key, value) in &var map",
                            iterable.span,
                        );
                        (self.declare("", item, false, view, iterable.span), None)
                    }
                    Names::One(name, _) => {
                        let var = self.element(name, item, writable, view, head, sequence);
                        (var, None)
                    }
                    Names::Skip => (self.declare("", item, writable, view, iterable.span), None),
                    Names::Tuple(parts) => {
                        let var = self.declare("", item, writable, view, iterable.span);
                        let unpack = self.view_names(parts, item, writable, head, sequence);
                        if walked != Walked::List {
                            self.fix_key(&unpack);
                        }
                        (var, Some(unpack))
                    }
                };
                Walk { seq, var, unpack }
            })
            .collect();
        let (body, _) = self.loop_body(|this| this.branch(body));
        self.leave();
        if index.is_none()
            && let [walk] = &walks[..]
            && let Some(stmts) = self
                .fuse_for(iterable, walk, &body)
                .or_else(|| self.fuse_picks(iterable, walk, &body))
        {
            return StmtKind::Block(Block { stmts });
        }
        StmtKind::ForEach {
            index,
            walks,
            body,
            within: iterable.span,
        }
    }

    /// `for x in chain { body }`, `chain` some `map` and `filter` calls on
    /// a list, walked as that list with no Vec made, when `x` owns no
    /// memory, no step can panic and `body` is [`Plain`].
    fn fuse_for(&mut self, iterable: &Expression, walk: &Walk, body: &Block) -> Option<Vec<Stmt>> {
        let Place::Temp(vec) = &walk.seq else {
            return None;
        };
        if !matches!(iterable.kind, ExpressionKind::Call { .. }) {
            return None;
        }
        let (list, steps, read) = self.chain(vec)?;
        let maps = steps.iter().any(|step| step.map);
        let item = self.local_ty(walk.var);
        let stores = walk
            .unpack
            .as_ref()
            .is_some_and(|unpack| !stores(unpack).is_empty());
        if maps && walk.unpack.is_some()
            || stores
            || self.cx.owns_heap(item)
            || steps.iter().any(|step| step.traps)
            || !self.plain_body(body, &read)
        {
            return None;
        }
        let walked = (!maps).then_some(walk);
        Some(self.fused_loop(list, steps, walked, |this, item| {
            let mut stmts = Vec::new();
            if item != walk.var {
                let value = this.read_local(item, iterable.span);
                stmts.push(Stmt {
                    kind: StmtKind::Let(walk.var, value),
                    span: iterable.span,
                });
            }
            stmts.extend(body.stmts.iter().cloned());
            stmts
        }))
    }

    /// `chain.sum()`, `product()`, `min()`, `max()` or `len()`, `chain` some
    /// `map` and `filter` calls on a list, as one loop over that list with no
    /// Vec made. `any` and `all` stay eager: stopping at the answer would skip
    /// the panics the steps give on the elements after it.
    pub(super) fn fuse_consumer(&mut self, call: &Expr) -> Option<Expr> {
        let (name, args) = match &call.kind {
            ExprKind::Builtin(Builtin::Len, args) => ("len", args),
            ExprKind::Call(id, args) => {
                let name = ["sum", "product", "min", "max"]
                    .into_iter()
                    .find(|name| self.calls(*id, name))?;
                (name, args)
            }
            _ => return None,
        };
        let (ty, span) = (self.resolve(call.ty), call.span);
        let number = match self.cx.types.kind(ty) {
            TyKind::Optional(elem) => *elem,
            _ => ty,
        };
        let float = self.cx.types.is_float(number);
        let init = match name {
            _ if !self.cx.types.is_number(number) => return None,
            "min" | "max" => ExprKind::None,
            "product" if float => ExprKind::Float(1.0),
            "product" => ExprKind::Int(1),
            _ if float => ExprKind::Float(0.0),
            _ => ExprKind::Int(0),
        };
        let (list, steps, _) = self.chain(temp_vec(args.first()?)?)?;
        let init = self.mk(init, ty, span);
        let total = self.declare("", ty, true, false, span);
        let stmt = |kind| Stmt { kind, span };
        let mut stmts = vec![stmt(StmtKind::Let(total, init))];
        stmts.extend(self.fused_loop(list, steps, None, |this, item| {
            vec![stmt(this.consume_item(name, total, item, span))]
        }));
        stmts.push(stmt(StmtKind::Expr(self.read_local(total, span))));
        Some(self.mk(ExprKind::Block(Block { stmts }), ty, span))
    }

    /// What consumer `name` does with each `item`, keeping its result in
    /// `total`.
    fn consume_item(&mut self, name: &str, total: LocalId, item: LocalId, span: Span) -> StmtKind {
        let (ty, value) = (self.local_ty(total), self.read_local(item, span));
        let place = Place::Local(total);
        let (cond, set) = match name {
            "sum" | "product" | "len" => {
                let (op, value) = match name {
                    "sum" => (BinOp::Add, value),
                    "product" => (BinOp::Mul, value),
                    _ => (BinOp::Add, self.mk(ExprKind::Int(1), ty, span)),
                };
                let value = Box::new(value);
                let add = ExprKind::CompoundAssign { place, op, value };
                return StmtKind::Expr(self.mk(add, Types::VOID, span));
            }
            _ => {
                let best = self.read_local(total, span);
                let none = ExprKind::Builtin(Builtin::IsNone, vec![best.clone()]);
                let best = ExprKind::Builtin(Builtin::Unwrap, vec![best]);
                let best = self.mk(best, value.ty, span);
                let op = if name == "min" { BinOp::Lt } else { BinOp::Gt };
                let better = ExprKind::Binary(op, Box::new(value.clone()), Box::new(best));
                let [none, better] =
                    [none, better].map(|kind| Box::new(self.mk(kind, Types::BOOL, span)));
                let some = self.mk(ExprKind::Some(Box::new(value)), ty, span);
                (ExprKind::Or(none, better), some)
            }
        };
        let set = ExprKind::Assign {
            place,
            value: Box::new(set),
            drop_old: false,
        };
        let stmts = vec![Stmt {
            kind: StmtKind::Expr(self.mk(set, Types::VOID, span)),
            span,
        }];
        let cond = self.mk(cond, Types::BOOL, span);
        StmtKind::If {
            cond,
            then: Block { stmts },
            otherwise: None,
        }
    }

    /// Whether a loop `body` is [`Plain`], beside the chain reading `read`.
    fn plain_body(&mut self, body: &Block, read: &[LocalId]) -> bool {
        let locals: Vec<Ty> = self.locals.iter().map(|local| local.ty).collect();
        let mut read = read.to_vec();
        read.extend(
            (0..self.locals.len())
                .filter(|&at| self.borrowed[at])
                .map(|at| LocalId(at as u32)),
        );
        let plain = Plain {
            locals: &locals,
            read: &read,
            body: true,
            traps: true,
        };
        self.plain_block(&mut body.clone(), &plain)
    }

    fn plain_block(&mut self, block: &mut Block, plain: &Plain) -> bool {
        block
            .stmts
            .iter_mut()
            .all(|stmt| self.plain_stmt(stmt, plain))
    }

    fn plain_stmt(&mut self, stmt: &mut Stmt, plain: &Plain) -> bool {
        match &mut stmt.kind {
            StmtKind::Let(local, value) => {
                self.droppless(plain.locals[local.0 as usize]) && self.plain(value, plain)
            }
            StmtKind::Expr(value) => self.plain(value, plain),
            StmtKind::Return(value) => {
                !plain.body && value.as_mut().is_none_or(|value| self.plain(value, plain))
            }
            StmtKind::Continue | StmtKind::Break => true,
            StmtKind::If {
                cond,
                then,
                otherwise,
            } => {
                self.plain(cond, plain)
                    && self.plain_block(then, plain)
                    && otherwise
                        .as_mut()
                        .is_none_or(|block| self.plain_block(block, plain))
            }
            StmtKind::While { cond, body } => {
                self.plain(cond, plain) && self.plain_block(body, plain)
            }
            StmtKind::ForRange {
                start, end, body, ..
            } => {
                self.plain(start, plain) && self.plain(end, plain) && self.plain_block(body, plain)
            }
            StmtKind::Block(block) => self.plain_block(block, plain),
            StmtKind::ForEach { .. } => false,
        }
    }

    fn plain(&mut self, expr: &mut Expr, plain: &Plain) -> bool {
        if let ExprKind::Block(block) = &mut expr.kind {
            return self.plain_block(block, plain);
        }
        let traps = plain.traps;
        let checked = |op: &BinOp, ty: Ty, types: &Types| {
            let int = types.as_int(ty).is_some();
            int && matches!(
                op,
                BinOp::Add
                    | BinOp::Sub
                    | BinOp::Mul
                    | BinOp::Div
                    | BinOp::Rem
                    | BinOp::Shl
                    | BinOp::Shr
            )
        };
        let own = match &expr.kind {
            ExprKind::Int(_)
            | ExprKind::Float(_)
            | ExprKind::Bool(_)
            | ExprKind::Str(_)
            | ExprKind::Void
            | ExprKind::None
            | ExprKind::Block(_)
            | ExprKind::Read(_)
            | ExprKind::Copy(_)
            | ExprKind::And(..)
            | ExprKind::Or(..)
            | ExprKind::Unary(UnOp::Not, _) => true,
            ExprKind::Move(_)
            | ExprKind::Tuple(_)
            | ExprKind::Struct(_)
            | ExprKind::Array(_)
            | ExprKind::ArrayRepeat(..)
            | ExprKind::Variant(..)
            | ExprKind::Some(_)
            | ExprKind::Ok(_)
            | ExprKind::Err(_) => self.droppless(expr.ty),
            ExprKind::AddressOf(_) => matches!(
                self.cx.types.kind(expr.ty),
                TyKind::Ref(_) | TyKind::Slice(_)
            ),
            ExprKind::Unary(UnOp::Neg, _) | ExprKind::Cast(_) => traps,
            ExprKind::Binary(BinOp::PtrAdd | BinOp::PtrSub, ..) => false,
            ExprKind::Binary(op @ (BinOp::Div | BinOp::Rem), _, right) => {
                traps
                    || !checked(op, right.ty, &self.cx.types)
                    || matches!(right.kind, ExprKind::Int(value) if value != 0 && value != -1)
            }
            ExprKind::Binary(op, left, _) => traps || !checked(op, left.ty, &self.cx.types),
            ExprKind::Builtin(builtin, _) => match builtin {
                Builtin::Len
                | Builtin::VecIsEmpty
                | Builtin::IsSome
                | Builtin::IsNone
                | Builtin::IsOk
                | Builtin::IsErr
                | Builtin::Bits(_)
                | Builtin::Sqrt => true,
                Builtin::Unwrap | Builtin::UnwrapErr | Builtin::Slice => traps,
                _ => false,
            },
            ExprKind::Assign { place, value, .. } => self.writable(place, value.ty, plain),
            ExprKind::CompoundAssign { place, op, value } => {
                self.writable(place, value.ty, plain)
                    && (traps || !checked(op, value.ty, &self.cx.types))
            }
            ExprKind::Match { scrutinee, arms } => {
                let scrutinee_ty = self.place_ty(scrutinee);
                scrutinee_ty.is_some_and(|ty| self.droppless(ty))
                    && arms.iter().all(|arm| {
                        arm.bindings
                            .iter()
                            .all(|(local, _)| self.droppless(plain.locals[local.0 as usize]))
                    })
            }
            ExprKind::Print { .. } => plain.body,
            ExprKind::Assert { .. } => plain.body && traps,
            ExprKind::Call(..)
            | ExprKind::Try(_)
            | ExprKind::Unpack { .. }
            | ExprKind::Asm(_)
            | ExprKind::VecLiteral(_)
            | ExprKind::VecRepeat(..) => false,
        };
        let index = match &expr.kind {
            ExprKind::Read(place)
            | ExprKind::Copy(place)
            | ExprKind::Move(place)
            | ExprKind::AddressOf(place)
            | ExprKind::Match {
                scrutinee: place, ..
            } => indexes(place),
            _ => false,
        };
        let mut children = true;
        expr.for_each_child(&mut |child| children &= self.plain(child, plain));
        own && children && (traps || !index)
    }

    /// Whether `plain` code may write `place`: a local of its own, or a
    /// field of one, that the chain does not read and whose old value runs
    /// no drop.
    fn writable(&mut self, place: &Place, ty: Ty, plain: &Plain) -> bool {
        let Place::Local(own) = place.base() else {
            return false;
        };
        !indexes(place) && !plain.read.contains(own) && self.droppless(ty)
    }

    fn droppless(&mut self, ty: Ty) -> bool {
        let ty = self.resolve(ty);
        !self.cx.runs_drop(ty)
    }

    fn read_local(&mut self, local: LocalId, span: Span) -> Expr {
        let ty = self.local_ty(local);
        self.mk(ExprKind::Read(Place::Local(local)), ty, span)
    }

    /// The list a chain of `map` and `filter` calls making `vec` starts
    /// from, its steps, and the locals they read, when the steps can run one
    /// element at a time: making the list does nothing else, and each
    /// closure only reads.
    fn chain(&mut self, vec: &Expr) -> Option<(Expr, Vec<Step>, Vec<LocalId>)> {
        let ExprKind::Call(id, args) = &vec.kind else {
            return None;
        };
        let map = self.calls(*id, "map");
        let [list, closure] = &args[..] else {
            return None;
        };
        if !map && !self.calls(*id, "filter") {
            return None;
        }
        let (list, mut steps, mut read) = match temp_vec(list).and_then(|inner| self.chain(inner)) {
            Some(found) => found,
            None => {
                let mut walked = list.clone();
                let read = reads(&mut walked);
                let open = self.resolve(list.ty);
                let only = Plain {
                    locals: &[],
                    read: &[],
                    body: true,
                    traps: true,
                };
                if read.is_empty()
                    || self.cx.types.contains_var(open)
                    || !self.plain(&mut walked, &only)
                {
                    return None;
                }
                (list.clone(), Vec::new(), read)
            }
        };
        steps.push(self.step(closure, map, &mut read)?);
        Some((list, steps, read))
    }

    /// The step `closure` makes, mapping or filtering, when it only reads
    /// and maps to a value that owns no memory; the locals it captures go
    /// to `read`.
    fn step(&mut self, closure: &Expr, map: bool, read: &mut Vec<LocalId>) -> Option<Step> {
        let ExprKind::Struct(fields) = &closure.kind else {
            return None;
        };
        let (_, ret) = self.cx.types.closure_sig(closure.ty)?;
        let (body, named) = self.cx.closure_body(closure.ty);
        if named || self.cx.types.contains_var(ret) || map && self.cx.owns_heap(ret) {
            return None;
        }
        for (_, field) in fields {
            let ExprKind::AddressOf(place) = &field.kind else {
                return None;
            };
            read.push(place.root()?);
        }
        let function = self.cx.functions[body.0 as usize].as_ref()?;
        let mut stmts = function.body.clone();
        let locals: Vec<Ty> = function.locals.iter().map(|local| local.ty).collect();
        let mut plain = Plain {
            locals: &locals,
            read: &[],
            body: false,
            traps: true,
        };
        if !self.plain_block(&mut stmts, &plain) {
            return None;
        }
        plain.traps = false;
        let traps = !self.plain_block(&mut stmts, &plain);
        Some(Step {
            map,
            closure: closure.clone(),
            body,
            ret,
            traps,
        })
    }

    /// Whether `id` is the prelude's `__zeru_vec_<name>`.
    fn calls(&self, id: FnId, name: &str) -> bool {
        let Some(def) = self.cx.queued.get(id.0 as usize).and_then(|f| f.def) else {
            return false;
        };
        let item = self.cx.items.item(def);
        item.module == ModuleId::PRELUDE && item.name.strip_prefix("__zeru_vec_") == Some(name)
    }

    /// The loop walking `list`, as `walk` names each element or as a local
    /// of its own, that runs `steps` on each one and `then` on the item they
    /// give, after the statements keeping their closures.
    fn fused_loop(
        &mut self,
        list: Expr,
        steps: Vec<Step>,
        walk: Option<&Walk>,
        then: impl FnOnce(&mut Self, LocalId) -> Vec<Stmt>,
    ) -> Vec<Stmt> {
        let span = list.span;
        let stmt = |kind| Stmt { kind, span };
        let (var, unpack) = match walk {
            Some(walk) => (walk.var, walk.unpack.clone()),
            None => {
                let elem = self.cx.types.elem(list.ty).expect("a chain walks a list");
                let view = self.cx.owns_heap(elem);
                (self.declare("", elem, false, view, span), None)
            }
        };
        let (mut stmts, mut body, mut item) = (Vec::new(), Vec::new(), var);
        for step in steps {
            let env = self.declare("", step.closure.ty, false, false, span);
            let address = self.address(Place::Local(env), step.closure.ty, false, span);
            stmts.push(stmt(StmtKind::Let(env, step.closure)));
            let ty = self.local_ty(item);
            let arg = match self.cx.owns_heap(ty) {
                true => self.address(Place::Local(item), ty, false, span),
                false => self.read_local(item, span),
            };
            let args = vec![address, arg];
            let call = self.mk(ExprKind::Call(step.body, args), step.ret, span);
            if step.map {
                item = self.declare("", step.ret, false, false, span);
                body.push(stmt(StmtKind::Let(item, call)));
            } else {
                let skip = ExprKind::Unary(UnOp::Not, Box::new(call));
                let cond = self.mk(skip, Types::BOOL, span);
                let then = Block {
                    stmts: vec![stmt(StmtKind::Continue)],
                };
                body.push(stmt(StmtKind::If {
                    cond,
                    then,
                    otherwise: None,
                }));
            }
        }
        body.extend(then(self, item));
        let walks = vec![Walk {
            seq: Place::Temp(Box::new(list)),
            var,
            unpack,
        }];
        let body = Block { stmts: body };
        stmts.push(stmt(StmtKind::ForEach {
            index: None,
            walks,
            body,
            within: span,
        }));
        stmts
    }

    /// `for c in v.combinations(k) { body }`, or `combinations_with_replacement`
    /// or `permutations`, walked one pick at a time in a buffer `c` views,
    /// with no Vec of every pick made, when `body` is [`Plain`].
    fn fuse_picks(
        &mut self,
        iterable: &Expression,
        walk: &Walk,
        body: &Block,
    ) -> Option<Vec<Stmt>> {
        let (id, list, k, elem) = fused_call(&self.cx.types, walk)?;
        let kind = [
            "combinations",
            "combinations_with_replacement",
            "permutations",
        ]
        .iter()
        .position(|name| self.calls(id, name))?;
        let read = reads(&mut list.clone());
        if read.is_empty() || walk.unpack.is_some() || !self.plain_body(body, &read) {
            return None;
        }
        let span = iterable.span;
        let def = self.cx.items.lookup_type(ModuleId::PRELUDE, "ZeruPicks")?;
        let picks_ty = self.cx.types.intern(TyKind::Adt(def, vec![elem]));
        self.cx.note_adt(picks_ty, span);
        let mut function = |name| {
            let def = self.cx.prelude_def(name);
            self.cx.instance(def, vec![elem], span)
        };
        let (new, next) = (function("__zeru_picks_new"), function("__zeru_picks_next"));
        let list_local = self.declare("", list.ty, false, false, span);
        let picks = self.declare("", picks_ty, true, false, span);
        let seq = self.mk(ExprKind::Read(Place::Local(list_local)), list.ty, span);
        let kind = self.mk(ExprKind::Int(kind as i128), Types::U8, span);
        let start = self.mk(
            ExprKind::Call(new, vec![seq.clone(), kind, k.clone()]),
            picks_ty,
            span,
        );
        let env = self.address(Place::Local(picks), picks_ty, true, span);
        let cond = self.mk(ExprKind::Call(next, vec![env, seq]), Types::BOOL, span);
        let pick = Place::Field(Box::new(Place::Local(picks)), 0);
        let item = self.mk(
            ExprKind::Read(pick),
            self.locals[walk.var.0 as usize].ty,
            span,
        );
        let mut stmts = vec![Stmt {
            kind: StmtKind::Let(walk.var, item),
            span,
        }];
        stmts.extend(body.stmts.iter().cloned());
        let stmt = |kind| Stmt { kind, span };
        Some(vec![
            stmt(StmtKind::Let(list_local, list.clone())),
            stmt(StmtKind::Let(picks, start)),
            stmt(StmtKind::While {
                cond,
                body: Block { stmts },
            }),
        ])
    }

    /// Whether `function` is `zip`, which only a `for` walks, rather than a
    /// function of that name.
    fn is_zip(&self, function: &Expression) -> bool {
        matches!(&function.kind, ExpressionKind::Identifier(name) if name == "zip")
            && self.builtin_name("zip")
    }

    /// Whether `name` means the built-in of that name: no local or item of
    /// the program takes it.
    pub(super) fn builtin_name(&self, name: &str) -> bool {
        self.local(name).is_none()
            && self
                .cx
                .items
                .lookup_value(self.scope.module, name)
                .is_none()
    }

    /// Whether `name` means the compiler's own function of that name, which
    /// only the standard library calls.
    pub(super) fn internal_name(&self, name: &str) -> bool {
        self.local(name).is_none() && self.cx.items.std_module(self.scope.module)
    }

    /// Make the key a loop over a map names unchangeable, as changing it
    /// would lose the entry.
    fn fix_key(&mut self, unpack: &Unpack) {
        fn fix_all(fx: &mut FnCx<'_, '_>, unpack: &Unpack) {
            match unpack {
                Unpack::Declare(local) => fx.fix(*local, Fixed::Key),
                Unpack::Tuple(parts) => parts.iter().for_each(|part| fix_all(fx, part)),
                Unpack::Skip | Unpack::Store(_) => {}
            }
        }
        if let Unpack::Tuple(parts) = unpack
            && let Some(key) = parts.first()
        {
            fix_all(self, key);
        }
    }

    /// The std collection `ty` is, which a `for` walks by its entries.
    fn walked(&self, ty: Ty) -> Walked {
        let Some(def) = self
            .cx
            .is_struct(ty)
            .filter(|&def| self.cx.items.is_std(def))
        else {
            return Walked::List;
        };
        match self.cx.items.item(def).name.as_str() {
            "hashmap::HashMap" => Walked::Map,
            "hashset::HashSet" => Walked::Set,
            _ => Walked::List,
        }
    }

    /// The field `name` of the struct at `place`, of type `ty`.
    fn field_of(&mut self, place: Place, ty: Ty, name: &str) -> (Place, Ty) {
        let fields = self.cx.fields_of(ty);
        let at = fields
            .iter()
            .position(|(field, _)| field == name)
            .expect("a std collection has the field");
        (Place::Field(Box::new(place), at as u32), fields[at].1)
    }

    /// What a `for` walks: the place of the sequence, the type of its
    /// elements, whether the loop may write them, and whether it walks a
    /// map or a set, by the list of their entries.
    fn sequence(&mut self, iterable: &Expression) -> (Place, Ty, bool, Walked) {
        let (inner, mut writable, explicit) = match &iterable.kind {
            ExpressionKind::BorrowRefMut(inner)
                if !matches!(inner.kind, ExpressionKind::Slice { .. }) =>
            {
                (inner.as_ref(), true, true)
            }
            ExpressionKind::BorrowRef(inner) => (inner.as_ref(), false, true),
            _ => (iterable, false, false),
        };
        let (place, ty) = self.place(inner);
        let through_var = matches!(
            self.cx.types.kind(ty),
            TyKind::RefMut(_) | TyKind::SliceMut(_)
        );
        let seq = self.through_ref(place, ty, inner.span);
        if through_var && !explicit {
            writable = true;
        } else if writable && !through_var {
            self.require_mutable(&seq.0, inner, iterable.span);
        }
        let walked = self.walked(seq.1);
        let seq = match walked {
            Walked::List => seq,
            Walked::Map => self.field_of(seq.0, seq.1, "pairs"),
            Walked::Set => {
                let (members, ty) = self.field_of(seq.0, seq.1, "members");
                self.field_of(members, ty, "pairs")
            }
        };
        let seq_ty = seq.1;
        let item = match self.cx.types.kind(seq_ty) {
            TyKind::Array(elem, _) | TyKind::Vec(elem) | TyKind::SliceMut(elem) => *elem,
            TyKind::Slice(elem) if !writable => *elem,
            TyKind::Error => Types::ERROR,
            _ => {
                let shown = if writable {
                    let inner = self.ty(seq_ty);
                    format!("&var {inner}")
                } else {
                    self.ty(seq_ty)
                };
                self.error(format!("{shown} is not iterable"), iterable.span);
                Types::ERROR
            }
        };
        (seq.0, item, writable, walked)
    }

    /// Report a name `names` gives twice, which would hide the first.
    fn named_once(&mut self, names: &[Names], span: Span) {
        fn collect<'n>(names: &'n [Names], all: &mut Vec<&'n String>) {
            for names in names {
                match names {
                    Names::One(name, _) => all.push(name),
                    Names::Tuple(inner) => collect(inner, all),
                    Names::Skip => {}
                }
            }
        }
        let mut all = Vec::new();
        collect(names, &mut all);
        if let Some(name) = super::first_duplicate(all) {
            self.error(format!("'{name}' is named twice"), span);
        }
    }

    /// Resolve each written type annotation in `names` once, recording each
    /// leaf in pre-order in `flat` and returning the whole type when every
    /// part has one.
    fn resolve_name_types(
        &mut self,
        names: &Names,
        span: Span,
        flat: &mut Vec<Option<Ty>>,
    ) -> Option<Ty> {
        match names {
            Names::One(_, Some(spec)) => {
                let ty = self.resolve_type(spec, span);
                flat.push(Some(ty));
                Some(ty)
            }
            Names::One(_, None) => {
                flat.push(None);
                None
            }
            Names::Skip => None,
            Names::Tuple(names) => {
                let mut parts = Vec::with_capacity(names.len());
                let mut all = true;
                for name in names {
                    match self.resolve_name_types(name, span, flat) {
                        Some(ty) => parts.push(ty),
                        None => all = false,
                    }
                }
                all.then(|| self.cx.types.intern(TyKind::Tuple(parts)))
            }
        }
    }

    /// The parts of a tuple of type `ty` that `names` declare, `mutable`
    /// for `var`, each checked against its written type.
    fn declare_names(
        &mut self,
        names: &[Names],
        resolved: Vec<Option<Ty>>,
        ty: Ty,
        mutable: bool,
        span: Span,
    ) -> Unpack {
        let mut resolved = resolved.into_iter();
        self.unpack(names, ty, span, &mut |fx, _, name, part| {
            if let Some(want) = resolved.next().flatten()
                && want != part
                && !fx.cx.types.is_error(want)
                && !fx.cx.types.is_error(part)
            {
                let (want, got) = (fx.ty(want), fx.ty(part));
                fx.error(
                    format!(
                        "Type mismatch for variable '{name}'. Annotated as {want} but got {got}"
                    ),
                    span,
                );
            }
            fx.declare(name, part, mutable, false, span)
        })
    }

    /// The local a `for` names `name` for each element, or a part of one.
    fn element(
        &mut self,
        name: &str,
        ty: Ty,
        writable: bool,
        view: bool,
        span: Span,
        sequence: Span,
    ) -> LocalId {
        let local = self.declare(name, ty, writable, view, span);
        if !writable {
            self.fix(local, Fixed::Element(sequence));
        }
        local
    }

    /// The parts of each element of type `ty` a `for` names, each a view of
    /// the element's part or a copy of it, as the element itself would be.
    fn view_names(
        &mut self,
        names: &[Names],
        ty: Ty,
        writable: bool,
        span: Span,
        sequence: Span,
    ) -> Unpack {
        self.unpack(names, ty, span, &mut |fx, _, name, part| {
            let view = writable || fx.cx.owns_heap(part);
            fx.element(name, part, writable, view, span, sequence)
        })
    }

    /// The parts of a tuple of type `ty` that `names` take apart, `leaf`
    /// making the local for each name, given with the type of its part.
    fn unpack(
        &mut self,
        names: &[Names],
        ty: Ty,
        span: Span,
        leaf: &mut dyn FnMut(&mut Self, &Names, &str, Ty) -> LocalId,
    ) -> Unpack {
        let parts = self.parts(names.len(), ty, span);
        let parts = names
            .iter()
            .zip(parts)
            .map(|(names, part)| match names {
                Names::Skip => Unpack::Skip,
                Names::Tuple(inner) => self.unpack(inner, part, span, leaf),
                Names::One(name, _) => Unpack::Declare(leaf(self, names, name, part)),
            })
            .collect();
        Unpack::Tuple(parts)
    }

    /// The types of the `count` parts of a tuple of type `ty`, or errors
    /// when it is not one.
    pub(super) fn parts(&mut self, count: usize, ty: Ty, span: Span) -> Vec<Ty> {
        match self.cx.types.kind(ty).clone() {
            TyKind::Tuple(parts) if parts.len() == count => parts,
            TyKind::Error => vec![Types::ERROR; count],
            _ => {
                let shown = self.ty(ty);
                let names = if count == 1 { "name" } else { "names" };
                self.error(
                    format!("Cannot take {shown} apart into {count} {names}"),
                    span,
                );
                vec![Types::ERROR; count]
            }
        }
    }

    /// A loop's body, checked by `body`, and whether a `break` leaves it.
    /// Control reaches past a loop as far as it reaches the loop, since the
    /// body may run no times.
    fn loop_body<T>(&mut self, body: impl FnOnce(&mut Self) -> T) -> (T, bool) {
        let before = self.diverges;
        self.breaks.push(false);
        let checked = body(self);
        self.diverges = before;
        (checked, self.breaks.pop().expect("pushed above"))
    }
}

/// Why a local cannot be assigned: declared `const`, a parameter not
/// declared `var`, a loop counter, an element a `for` reads, a key of a
/// map or set, or what a `match` arm binds.
#[derive(Clone, Copy, PartialEq)]
pub(super) enum Fixed {
    Const,
    Param,
    Lent,
    Counter,
    /// Read from the sequence written at the span.
    Element(Span),
    Key,
    Binding,
}

/// `text` as an operand: in parentheses unless it is names, calls and
/// indexing alone.
pub(super) fn operand(text: &str) -> String {
    let mut depth = 0;
    let closes = text.char_indices().find_map(|(at, c)| {
        depth += i32::from(c == '(') - i32::from(c == ')');
        (depth == 0).then_some(at)
    });
    let enclosed = text.starts_with('(') && closes == Some(text.len() - 1);
    match enclosed
        || text
            .chars()
            .all(|c| c.is_alphanumeric() || "_.[]()".contains(c))
    {
        true => text.to_string(),
        false => format!("({text})"),
    }
}

/// Whether `place` is part of a temporary value, not reached through a
/// pointer.
pub(super) fn in_temporary(place: &Place) -> bool {
    matches!(place.base(), Place::Temp(_))
}

/// How a `for` walks what it is given: as the list it is, or by the
/// entries of a map or the keys of a set.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Walked {
    List,
    Map,
    Set,
}

/// One `map` or `filter` of a chain a loop runs element by element: the
/// closure, the function it runs and what that returns.
/// What fused code may do, as it runs element by element between the
/// steps of a chain instead of after them: read, keep locals and write its
/// own locals the chain does not read, none of them running drop; a loop
/// `body` may also print and leave an element with `continue`, a closure
/// return; panic only when `traps`. Anything else (a call, a write through
/// a reference or an index, leaving the loop) keeps the chain eager.
struct Plain<'a> {
    locals: &'a [Ty],
    read: &'a [LocalId],
    body: bool,
    traps: bool,
}

struct Step {
    map: bool,
    closure: Expr,
    body: FnId,
    ret: Ty,
    /// Whether the closure can panic, which a `for` running it element by
    /// element would do after the body of the elements before.
    traps: bool,
}

/// The Vec a temporary `&v` or `&v[0..]` refers to.
fn temp_vec(expr: &Expr) -> Option<&Expr> {
    let expr = match &expr.kind {
        ExprKind::Builtin(Builtin::Slice, args) => &args[0],
        _ => expr,
    };
    match &expr.kind {
        ExprKind::AddressOf(Place::Temp(vec)) => Some(vec),
        _ => None,
    }
}

/// The locals `expr` reads, at any depth, as `v` in `&v[1..]`.
fn reads(expr: &mut Expr) -> Vec<LocalId> {
    let mut found = match &expr.kind {
        ExprKind::Read(place) | ExprKind::Copy(place) | ExprKind::AddressOf(place) => {
            place.root().into_iter().collect()
        }
        _ => Vec::new(),
    };
    expr.for_each_child(&mut |e| found.extend(reads(e)));
    found
}

/// Whether reaching `place` indexes, which can panic.
fn indexes(place: &Place) -> bool {
    match place {
        Place::Index(..) => true,
        Place::Field(base, _) => indexes(base),
        _ => false,
    }
}

fn fused_call<'a>(types: &Types, walk: &'a Walk) -> Option<(FnId, &'a Expr, &'a Expr, Ty)> {
    let Place::Temp(call) = &walk.seq else {
        return None;
    };
    let ExprKind::Call(id, args) = &call.kind else {
        return None;
    };
    let [list, arg] = &args[..] else {
        return None;
    };
    let TyKind::Slice(elem) = *types.kind(list.ty) else {
        return None;
    };
    Some((*id, list, arg, elem))
}

/// The existing places a tuple is taken apart into.
fn stores(unpack: &Unpack) -> Vec<&Place> {
    match unpack {
        Unpack::Store(place) => vec![place],
        Unpack::Tuple(parts) => parts.iter().flat_map(stores).collect(),
        Unpack::Declare(_) | Unpack::Skip => Vec::new(),
    }
}

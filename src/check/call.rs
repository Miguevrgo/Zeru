//! Calls: functions, methods, generic inference, the constructors of enums,
//! results and Vecs, the built-in methods, and `print`.

use std::os::unix::ffi::OsStrExt;

use crate::ast::{Expression, ExpressionKind, TypeSpec};
use crate::errors::{Span, ZeruError};
use crate::items::{DefId, ItemKind};
use crate::tir::{
    Arm, BinOp, BitOp, Block, Builtin, Expr, ExprKind, Payload, Place, Sink, Stmt, StmtKind, Test,
    Walk,
};
use crate::token::Token;
use crate::ty::{Ty, TyKind, Types};

use super::body::FnCx;
use super::expr::written_value;
use super::{Receiver, suggest};

/// The built-in ways to write text: to stdout or stderr, with or without a
/// newline after.
const PRINTS: &[&str] = &["print", "println", "eprint", "eprintln"];

/// Copies a count of bytes from a source to a destination; the compiler
/// emits it.
const COPY_FN: &str = "__zeru_copy_bytes";

/// Adds a copy of each element of a slice at the end of a Vec; the
/// compiler emits it.
const EXTEND_FN: &str = "__zeru_extend";

/// The bits a hash map hashes for a key; the compiler computes them.
const HASH_BITS_FN: &str = "__zeru_hash_bits";
/// str methods, each the prelude's `__zeru_str_<name>` with the str first.
const STR_METHODS: &[&str] = &[
    "split",
    "contains",
    "find",
    "lines",
    "trim",
    "to_lowercase",
    "to_uppercase",
    "starts_with",
    "ends_with",
    "parse",
];

/// The Vec methods written in the prelude besides the slice ones, each
/// `__zeru_vec_<name>`, taking a reference to the Vec first.
const VEC_STD_METHODS: &[&str] = &["dedup", "extend"];

/// The prelude's methods that only read the elements: slices have them, and
/// a Vec reaches them through a slice of all of it.
const SLICE_METHODS: &[&str] = &[
    "contains",
    "binary_search",
    "sum",
    "product",
    "min",
    "max",
    "windows",
    "chunks",
    "map",
    "filter",
    "any",
    "all",
    "join",
    "combinations",
    "combinations_with_replacement",
    "permutations",
];

/// The prelude's methods that move the elements around: a `&var [T]` has
/// them, and a Vec reaches them through one of all of it.
const SLICE_MUT_METHODS: &[&str] = &[
    "sort",
    "sort_by",
    "sort_by_key",
    "swap",
    "reverse",
    "rotate_left",
    "rotate_right",
];

/// The `Vec` methods besides the slice ones that change it, so need a
/// receiver declared `var`.
const VEC_MUTATORS: &[&str] = &[
    "dedup",
    "extend",
    "push",
    "pop",
    "clear",
    "insert",
    "remove",
    "reserve",
    "shrink_to_fit",
];

/// The `Vec` methods the compiler builds in.
const VEC_BUILTINS: &[(&str, Builtin)] = &[
    ("len", Builtin::Len),
    ("capacity", Builtin::VecCapacity),
    ("is_empty", Builtin::VecIsEmpty),
    ("push", Builtin::VecPush),
    ("insert", Builtin::VecInsert),
    ("remove", Builtin::VecRemove),
    ("pop", Builtin::VecPop),
    ("get", Builtin::VecGet),
    ("clear", Builtin::VecClear),
    ("reserve", Builtin::VecReserve),
    ("shrink_to_fit", Builtin::VecShrinkToFit),
];

impl FnCx<'_, '_> {
    /// A call, `type_args` given only to a function declared with type
    /// parameters.
    pub(super) fn call(
        &mut self,
        function: &Expression,
        type_args: &[TypeSpec],
        args: &[Expression],
        expected: Option<Ty>,
        span: Span,
    ) -> Expr {
        let (call, name) = match &function.kind {
            ExpressionKind::Identifier(name) => (
                self.named_call(name, function.span, type_args, args, expected, span),
                name,
            ),
            ExpressionKind::Get { object, name } => {
                let call = self.method_call(object, name, type_args, args, expected, span);
                (self.fuse_consumer(&call).unwrap_or(call), name)
            }
            ExpressionKind::Try {
                operator: Token::Bang,
                value,
            } if matches!(&value.kind, ExpressionKind::Identifier(_)) => {
                let name = self.cx.sources.text(value.span).to_string();
                self.error(
                    format!("'{name}' is a function, called without !"),
                    function.span,
                )
                .help("drop the !")
                .fix(function.span, name);
                return self.reject_args(args, span);
            }
            _ => {
                let callee = self.expr(function, None).ty;
                if !self.cx.types.is_error(callee) {
                    self.error("Only a function or a method can be called", function.span);
                }
                return self.reject_args(args, span);
            }
        };
        let takes_types = matches!(
            call.kind,
            ExprKind::Call(..) | ExprKind::Builtin(Builtin::VecNew | Builtin::VecWithCapacity, _)
        );
        if !type_args.is_empty() && !takes_types && !self.cx.types.is_error(call.ty) {
            self.error(format!("'{name}' takes no type arguments"), span);
        }
        call
    }

    /// The error for `args` given where `subject` takes `wanted`: on the
    /// arguments not taken, with a fix removing them, or at `span` when some
    /// are missing.
    fn arity_error(
        &mut self,
        subject: &str,
        wanted: usize,
        args: &[Expression],
        span: Span,
    ) -> &mut ZeruError {
        let message = arity_message(subject, wanted, args.len());
        let Some(extra) = args.get(wanted) else {
            return self.error(message, span);
        };
        let last = args.last().map_or(extra.span, |arg| arg.span);
        let removed = match wanted {
            0 => Span::new(extra.span.start, last.end),
            _ => Span::new(args[wanted - 1].span.end, last.end),
        };
        self.error(message, Span::new(extra.span.start, last.end))
            .label("not taken")
            .help("remove what it does not take")
            .fix(removed, "")
    }

    pub(super) fn check_args_only(&mut self, args: &[Expression]) {
        for arg in args {
            if matches!(arg.kind, ExpressionKind::Closure(_)) {
                continue;
            }
            self.expr(arg, None);
        }
    }

    /// Check `args` of a call already reported as wrong, and stand in for it.
    fn reject_args(&mut self, args: &[Expression], span: Span) -> Expr {
        self.check_args_only(args);
        self.error_expr(span)
    }

    fn named_call(
        &mut self,
        name: &str,
        function_span: Span,
        type_args: &[TypeSpec],
        args: &[Expression],
        expected: Option<Ty>,
        span: Span,
    ) -> Expr {
        let module = self.scope.module;
        if self.names_closure(name)
            && let Some((place, ty)) = self.variable(name)
        {
            return self.call_closure(place, ty, args, span);
        }
        if PRINTS.contains(&name) && self.builtin_name(name) {
            return self.print(name, args, span);
        }
        if name == "assert" && self.builtin_name(name) {
            return self.assert(args, span);
        }
        if name == "format" && self.builtin_name(name) {
            return self.format_call(args, span);
        }
        if name == "zip" && self.builtin_name(name) {
            self.error(
                "zip walks two sequences side by side in a for: for (a, b) in zip(xs, ys)",
                span,
            );
            return self.reject_args(args, span);
        }
        if name == HASH_BITS_FN && self.internal_name(name) {
            let [key] = args else {
                self.error(format!("{name} takes one key"), span);
                return self.error_expr(span);
            };
            let key = self.expr(key, None);
            return self.mk(
                ExprKind::Builtin(Builtin::HashBits, vec![key]),
                Types::U64,
                span,
            );
        }
        if name == EXTEND_FN && self.internal_name(name) {
            let [vec, other] = args else {
                self.error(format!("{name} takes a Vec and a slice"), span);
                return self.error_expr(span);
            };
            let vec = self.expr(vec, None);
            let ty = vec.ty;
            let vec = self.mk(ExprKind::AddressOf(Place::Deref(Box::new(vec))), ty, span);
            let other = self.expr(other, None);
            return self.mk(
                ExprKind::Builtin(Builtin::VecExtend, vec![vec, other]),
                Types::VOID,
                span,
            );
        }
        if name == crate::tir::FLUSH_FN && self.internal_name(name) {
            return self.mk(
                ExprKind::Builtin(Builtin::Flush, Vec::new()),
                Types::VOID,
                span,
            );
        }
        if name == COPY_FN && self.internal_name(name) {
            let byte_ptr = self.cx.types.intern(TyKind::Ptr(Types::U8));
            if args.len() != 3 {
                self.error(
                    format!("{COPY_FN} takes a destination, a source and a count"),
                    span,
                );
                return self.reject_args(args, span);
            }
            let values = args
                .iter()
                .zip([byte_ptr, byte_ptr, Types::USIZE])
                .map(|(arg, want)| {
                    let value = self.expr(arg, Some(want));
                    self.coerce_or(value, want, arg.span, |want, got| {
                        format!("{COPY_FN} expects {want}, got {got}")
                    })
                })
                .collect();
            return self.mk(
                ExprKind::Builtin(Builtin::CopyBytes, values),
                Types::VOID,
                span,
            );
        }
        if name == "__zeru_sqrt" && self.internal_name(name) {
            let [value] = args else {
                self.error(format!("{name} takes one float"), span);
                return self.reject_args(args, span);
            };
            let value = self.expr(value, None);
            let ty = value.ty;
            if !self.cx.types.is_float(ty)
                && !self.cx.types.contains_param(ty)
                && !self.cx.types.is_error(ty)
            {
                self.error(format!("{name} takes a float"), span);
            }
            return self.mk(ExprKind::Builtin(Builtin::Sqrt, vec![value]), ty, span);
        }
        if self.internal_name(name)
            && let Some(expr) = self.slot_builtin(name, args, span)
        {
            return expr;
        }
        if let Some((owner, variant)) = name.rsplit_once("::")
            && let Some(def) = self.cx.items.lookup_type(module, owner)
        {
            match self.cx.items.item(def).kind {
                ItemKind::Enum => return self.variant(def, owner, variant, args, span),
                ItemKind::Struct => {
                    self.error(
                        format!("Call a struct's function with '.': {owner}.{variant}()"),
                        function_span,
                    );
                    return self.reject_args(args, span);
                }
                _ => {}
            }
        }
        if name == "replace" && self.builtin_name(name) {
            return self.replace(args, span);
        }
        match name {
            "Ok" if self.builtin_name(name) => return self.ok(args, expected, span),
            "Err" if self.builtin_name(name) => return self.err(args, expected, span),
            _ => {}
        }
        let Some(def) = self
            .cx
            .items
            .lookup_value(module, name)
            .filter(|&def| self.cx.items.item(def).kind == ItemKind::Fn)
        else {
            if name == "Some" {
                let open = expected.is_none_or(|ty| {
                    matches!(self.cx.types.kind(ty), TyKind::Param(_) | TyKind::Infer(_))
                });
                if let ([inner], true) = (args, open) {
                    let mut value = self.expr(inner, None);
                    if self.cx.types.is_error(value.ty) {
                        return value;
                    }
                    self.consume(&mut value);
                    let ty = self.cx.types.intern(TyKind::Optional(value.ty));
                    return self.mk(ExprKind::Some(Box::new(value)), ty, span);
                }
                let sources = self.cx.sources;
                let error = self.error(
                    "Write the value itself, not Some(..): it becomes a T? wherever one is wanted",
                    span,
                );
                if let [inner] = args {
                    error
                        .help("drop the Some")
                        .fix(span, sources.text(inner.span));
                }
                return self.error_expr(span);
            }
            if self.own_name.as_deref() == Some(name) {
                self.error(
                    format!("A closure cannot call itself, and '{name}' is this one"),
                    span,
                )
                .help("write a named function to call itself");
                return self.error_expr(span);
            }
            if let Some((_, ty)) = self.variable(name) {
                if !self.cx.types.is_error(ty) {
                    let shown = self.ty(ty);
                    self.error(
                        format!("'{name}' is {shown}, not a function"),
                        function_span,
                    );
                }
                return self.reject_args(args, span);
            }
            self.no_function(name, function_span, args, span);
            return self.error_expr(span);
        };
        self.cx.check_visible(def, module, span);
        let Some(known) = self.known_type_args(def, Vec::new(), type_args, span) else {
            return self.reject_args(args, span);
        };
        let call = self.call_def(def, known, None, args, expected, span);
        if def == self.cx.prelude_def("exit") {
            self.diverges = true;
        }
        call
    }

    fn method_call(
        &mut self,
        object: &Expression,
        name: &str,
        type_args: &[TypeSpec],
        args: &[Expression],
        expected: Option<Ty>,
        span: Span,
    ) -> Expr {
        if let ExpressionKind::Identifier(type_name) = &object.kind
            && self.local(type_name).is_none()
        {
            if type_name == "Vec" {
                let expected = self.unwrap_expected(expected);
                return self.vec_static("Vec", name, type_args, args, expected, span);
            }
            if self.enum_dot(object, name, span) {
                return self.reject_args(args, span);
            }
            if type_name == "String" {
                if !type_args.is_empty() {
                    self.error("'String' takes no type arguments", span);
                    return self.reject_args(args, span);
                }
                if name == "from" {
                    let def = self.cx.prelude_def("__zeru_string_from");
                    return self.call_def(def, Vec::new(), None, args, expected, span);
                }
                return self.vec_static("String", name, &[], args, Some(Types::STRING), span);
            }
            if let Some(def) = self.cx.items.lookup_type(self.scope.module, type_name)
                && self.cx.items.item(def).kind == ItemKind::Struct
            {
                let Some((method, known)) =
                    self.static_callee(def, type_name, name, type_args, expected, span)
                else {
                    return self.reject_args(args, span);
                };
                return self.call_def(method, known, None, args, expected, span);
            }
        }

        let hint = expected
            .map(|ty| self.resolve(ty))
            .filter(|&ty| !self.cx.types.contains_var(ty))
            .filter(|_| name == "unwrap" && matches!(object.kind, ExpressionKind::Call { .. }));
        let (place, ty) = self.place_expecting(object, hint);
        let types = &self.cx.types;
        if types.is_error(ty) {
            return self.reject_args(args, span);
        }
        let name_at = self
            .cx
            .sources
            .word_in(Span::new(object.span.end, span.end), name);

        if name == "copy"
            && args.is_empty()
            && let TyKind::Optional(reference) = *self.cx.types.kind(ty)
            && let Some(inner) = self.cx.types.referent(reference)
        {
            if self.copies_drop(inner, span) {
                return self.error_expr(span);
            }
            return self.copy_referent(place, reference, inner, span);
        }
        let element = name == "copy"
            && self.in_instance
            && matches!(place, Place::Local(local) if self.is_element(local));
        let through = !element && self.cx.types.referent(ty).is_some();
        let (place, ty) = match element {
            true => (place, ty),
            false => self.through_ref(place, ty, object.span),
        };
        if name == "copy" && args.is_empty() {
            if self.copies_drop(ty, span) {
                return self.error_expr(span);
            }
            if self.cx.owns_heap(ty) {
                return self.mk(ExprKind::Copy(place), ty, span);
            }
            if !through && !self.in_instance {
                let shown = self.ty(ty);
                let object = self.cx.sources.text(object.span).to_string();
                self.error(
                    format!("{shown} holds no memory of its own, so it is copied already"),
                    span,
                )
                .help("drop the .copy()")
                .fix(span, object);
            }
            return self.mk(ExprKind::Read(place), ty, span);
        }
        if name == "join"
            && let Some(elem) = self.cx.types.elem(ty)
            && elem != Types::STR
        {
            let shown = self.ty(ty);
            self.error(format!("join() needs a list of str, not {shown}"), span);
            return self.error_expr(span);
        }
        if name == "sum"
            && let Some(elem) = self.cx.types.elem(ty)
            && let Some(at) = name_at
            && matches!(self.cx.types.kind(elem), TyKind::Slice(_))
        {
            let shown = self.ty(elem);
            self.error(
                format!("sum() adds numbers, and each element here is a {shown}"),
                span,
            )
            .help("sum each one with map")
            .fix(Span::new(at.start, span.end), "map(fn(w) w.sum())");
            return self.reject_args(args, span);
        }

        match self.cx.types.kind(ty).clone() {
            TyKind::Slice(_) | TyKind::SliceMut(_)
                if matches!(name, "len" | "is_empty") && args.is_empty() =>
            {
                let slice = self.mk(ExprKind::Read(place), ty, object.span);
                let len = self.mk(
                    ExprKind::Builtin(Builtin::Len, vec![slice]),
                    Types::USIZE,
                    span,
                );
                if name == "len" {
                    return len;
                }
                let zero = self.mk(ExprKind::Int(0), Types::USIZE, span);
                self.mk(
                    ExprKind::Binary(BinOp::Eq, Box::new(len), Box::new(zero)),
                    Types::BOOL,
                    span,
                )
            }
            TyKind::Array(_, len) if matches!(name, "len" | "is_empty") && args.is_empty() => {
                let value = match name {
                    "len" => self.mk(ExprKind::Int(len as i128), Types::USIZE, span),
                    _ => self.mk(ExprKind::Bool(len == 0), Types::BOOL, span),
                };
                if place.is_named() {
                    return value;
                }
                let pointer = self.cx.types.intern(TyKind::Ref(ty));
                let reach = self.mk(ExprKind::AddressOf(place), pointer, object.span);
                let value_ty = value.ty;
                let stmts = [reach, value]
                    .map(|expr| Stmt {
                        kind: StmtKind::Expr(expr),
                        span,
                    })
                    .into();
                self.mk(ExprKind::Block(Block { stmts }), value_ty, span)
            }
            TyKind::Vec(elem) if elem == Types::U8 && STR_METHODS.contains(&name) => {
                let text = self.mk(ExprKind::Read(place), ty, object.span);
                let text = self.view(text);
                self.str_method(text, name, type_args, args, expected, span)
            }
            TyKind::Vec(elem) => {
                let mutable = SLICE_MUT_METHODS.contains(&name) || VEC_MUTATORS.contains(&name);
                if mutable {
                    self.require_mutable(&place, object, span);
                }
                let receiver = self.address(place, ty, mutable, object.span);
                if SLICE_METHODS.contains(&name)
                    || SLICE_MUT_METHODS.contains(&name)
                    || VEC_STD_METHODS.contains(&name)
                {
                    let whole = match (SLICE_METHODS.contains(&name), mutable) {
                        (true, _) => Some(TyKind::Slice(elem)),
                        (false, true) if SLICE_MUT_METHODS.contains(&name) => {
                            Some(TyKind::SliceMut(elem))
                        }
                        _ => None,
                    };
                    let receiver = match whole {
                        Some(kind) => self.whole(receiver, kind, object.span),
                        None => receiver,
                    };
                    return self.slice_method(name, elem, receiver, args, expected, span);
                }
                self.vec_method(name, elem, receiver, args, name_at, span)
            }
            TyKind::Array(elem, _)
                if SLICE_METHODS.contains(&name) || SLICE_MUT_METHODS.contains(&name) =>
            {
                let mutable = SLICE_MUT_METHODS.contains(&name);
                if mutable {
                    self.require_mutable(&place, object, span);
                }
                let receiver = self.address(place, ty, mutable, object.span);
                let kind = match mutable {
                    true => TyKind::SliceMut(elem),
                    false => TyKind::Slice(elem),
                };
                let slice = self.whole(receiver, kind, object.span);
                self.slice_method(name, elem, slice, args, expected, span)
            }
            TyKind::SliceMut(elem) => {
                let slice = self.mk(ExprKind::Read(place), ty, object.span);
                if !SLICE_METHODS.contains(&name) && !SLICE_MUT_METHODS.contains(&name) {
                    self.no_method(ty, name, name_at, span);
                    return self.error_expr(span);
                }
                let slice = match SLICE_METHODS.contains(&name) {
                    true => Expr {
                        ty: self.cx.types.intern(TyKind::Slice(elem)),
                        ..slice
                    },
                    false => slice,
                };
                self.slice_method(name, elem, slice, args, expected, span)
            }
            TyKind::Slice(elem) => {
                if ty == Types::STR && STR_METHODS.contains(&name) {
                    let text = self.mk(ExprKind::Read(place), ty, object.span);
                    return self.str_method(text, name, type_args, args, expected, span);
                }
                if SLICE_METHODS.contains(&name) {
                    let slice = self.mk(ExprKind::Read(place), ty, object.span);
                    return self.slice_method(name, elem, slice, args, expected, span);
                }
                self.no_method(ty, name, name_at, span);
                self.error_expr(span)
            }
            TyKind::Optional(_) | TyKind::Result(..) => {
                match self.fallible_method(name, place, ty, object.span, args, span) {
                    Some(call) => call,
                    None => {
                        self.no_method(ty, name, name_at, span);
                        self.error_expr(span)
                    }
                }
            }
            TyKind::Adt(..) | TyKind::Ptr(_) => {
                let (place, struct_ty) = match *self.cx.types.kind(ty) {
                    TyKind::Ptr(_) => self.deref(place, ty, object.span),
                    _ => (place, ty),
                };
                let Some(owner) = self.cx.is_struct(struct_ty) else {
                    self.no_method(ty, name, name_at, span);
                    return self.error_expr(span);
                };
                let TyKind::Adt(_, struct_args) = self.cx.types.kind(struct_ty).clone() else {
                    unreachable!()
                };
                let Some(def) = self.cx.items.method(owner, name) else {
                    self.no_method(struct_ty, name, name_at, span);
                    return self.reject_args(args, span);
                };
                if name == "drop" {
                    self.error(
                        "drop runs on its own when the value goes away; it is never called by hand",
                        span,
                    );
                    return self.reject_args(args, span);
                }
                self.cx.check_visible(def, self.scope.module, span);
                let sig = self.cx.sig(def);
                let receiver = sig.as_ref().map(|sig| sig.receiver);
                match receiver {
                    Some(Receiver::None) => {
                        let full = self.cx.items.item(def).name.clone();
                        self.error(
                            format!("'{full}' takes no 'self'; call it on the type, not a value"),
                            span,
                        );
                        return self.reject_args(args, span);
                    }
                    Some(Receiver::Mutable) => self.require_mutable(&place, object, span),
                    _ => {}
                }
                let Some(known) = self.known_type_args(def, struct_args, type_args, span) else {
                    return self.reject_args(args, span);
                };
                let mutable = receiver == Some(Receiver::Mutable);
                let receiver = self.address(place, struct_ty, mutable, object.span);
                self.call_def(def, known, Some(receiver), args, expected, span)
            }
            TyKind::Int(_) if bit_op(name).is_some() => {
                let value = self.mk(ExprKind::Read(place), ty, object.span);
                self.bit_method(value, name, args, span)
            }
            _ => {
                self.no_method(ty, name, name_at, span);
                self.error_expr(span)
            }
        }
    }

    /// Report that no function `name`, written at `at` in the call `span`,
    /// exists, with the one meant when it can tell.
    fn no_function(&mut self, name: &str, at: Span, args: &[Expression], span: Span) {
        let module = self.scope.module;
        let sources = self.cx.sources;
        let receiver = match args.first() {
            Some(first) if !name.contains("::") => Some(self.expr(first, None).ty),
            _ => None,
        };
        let as_method = receiver.is_some_and(|ty| self.methods_of(ty).iter().any(|m| m == name));
        let items = self.cx.items;
        let functions = items.names_of(module, ItemKind::Fn, false);
        let error = self.cx.error(format!("Function '{name}' not defined"), at);
        if let Some((owner, function)) = name.rsplit_once("::") {
            let short = sources.last_word_in(at, function);
            match items.imported_module(module, owner) {
                _ if matches!(owner, "String" | "Vec") => {
                    error
                        .help("call a type's function with '.'")
                        .fix(at, format!("{owner}.{function}"));
                }
                Some(id) => {
                    let public = items.names_of(id, ItemKind::Fn, true);
                    suggest::did_you_mean(error, function, &public, short);
                }
                None if let Some(path) = items.program_module(owner) => {
                    suggest::suggest_import(sources, error, at, path, None);
                }
                None => match suggest::std_modules()
                    .iter()
                    .find(|m| m.0.rsplit('.').next() == Some(owner))
                {
                    Some((path, public)) => match public.iter().any(|p| p == function) {
                        true => suggest::suggest_import(sources, error, at, path, None),
                        false => {
                            error.help(format!("{path} has no '{function}'"));
                            suggest::did_you_mean(error, function, public, short);
                        }
                    },
                    None => {
                        error.help(format!("no module '{owner}' is imported"));
                    }
                },
            }
            return;
        }
        if name == "range" && (1..=2).contains(&args.len()) {
            let bounds: Vec<&str> = args.iter().map(|arg| sources.text(arg.span)).collect();
            let range = match bounds.as_slice() {
                [end] => format!("0..{end}"),
                [start, end] => format!("{start}..{end}"),
                _ => unreachable!("one or two bounds"),
            };
            error.help("a range is written start..end").fix(span, range);
        } else if as_method {
            let rest: Vec<&str> = args[1..].iter().map(|arg| sources.text(arg.span)).collect();
            let call = format!("{}.{name}({})", sources.text(args[0].span), rest.join(", "));
            error
                .help("it is a method; call it on the value")
                .fix(span, call);
        } else if let Some(path) = suggest::std_home(None, name) {
            let short = path.rsplit('.').next().unwrap_or_default();
            match items.imported_module(module, short) {
                Some(_) => {
                    error
                        .help(format!("it is in {path}; call it as {short}::{name}"))
                        .fix(at, format!("{short}::{name}"));
                }
                None => {
                    suggest::suggest_import(sources, error, at, path, None);
                    error.help(format!(
                        "'{name}' is in {path}; import it, and call it as {short}::{name}"
                    ));
                }
            }
        } else {
            suggest::did_you_mean(error, name, &functions, Some(at));
        }
    }

    /// The methods a value of `ty` has.
    pub(super) fn methods_of(&mut self, ty: Ty) -> Vec<String> {
        let names: Vec<&str> = match self.cx.types.kind(ty).clone() {
            TyKind::Ptr(inner) if self.cx.is_struct(inner).is_none() => Vec::new(),
            TyKind::Ref(inner) | TyKind::RefMut(inner) | TyKind::Ptr(inner) => {
                return self.methods_of(inner);
            }
            TyKind::Adt(def, _) if self.cx.is_struct(ty).is_some() => {
                let items = &self.cx.items;
                return items
                    .methods_of(def)
                    .map(|m| {
                        items
                            .item(m)
                            .name
                            .rsplit("::")
                            .next()
                            .unwrap_or_default()
                            .to_string()
                    })
                    .collect();
            }
            TyKind::Vec(elem) => {
                let text = elem == Types::U8;
                let strs = STR_METHODS.iter().filter(|_| text);
                VEC_BUILTINS
                    .iter()
                    .map(|(name, _)| name)
                    .chain(&["copy"])
                    .chain(SLICE_MUT_METHODS)
                    .chain(SLICE_METHODS)
                    .chain(VEC_STD_METHODS)
                    .chain(strs)
                    .copied()
                    .collect()
            }
            TyKind::Slice(_) if ty == Types::STR => STR_METHODS
                .iter()
                .chain(SLICE_METHODS)
                .chain(&["len", "is_empty"])
                .copied()
                .collect(),
            TyKind::Array(..) | TyKind::SliceMut(_) => SLICE_METHODS
                .iter()
                .chain(SLICE_MUT_METHODS)
                .chain(&["len", "is_empty"])
                .copied()
                .collect(),
            TyKind::Slice(_) => SLICE_METHODS
                .iter()
                .chain(&["len", "is_empty"])
                .copied()
                .collect(),
            TyKind::Optional(_) => vec!["is_some", "is_none", "unwrap", "copy"],
            TyKind::Result(..) => vec!["is_ok", "is_err", "unwrap", "unwrap_err"],
            TyKind::Int(_) => BIT_METHODS.iter().map(|&(name, _)| name).collect(),
            _ => Vec::new(),
        };
        names.into_iter().map(String::from).collect()
    }

    /// Report that `ty` has no method `name`, written at `name_at` in the
    /// call `span`, with the one meant when it can tell.
    fn no_method(&mut self, ty: Ty, name: &str, name_at: Option<Span>, span: Span) {
        let methods = self.methods_of(ty);
        let shown = self.ty(ty);
        let what = match self.cx.is_struct(ty) {
            Some(_) => format!("Struct '{shown}'"),
            None => shown,
        };
        let fixed_length = matches!(
            self.cx.types.kind(ty),
            TyKind::Slice(_) | TyKind::SliceMut(_)
        ) && ["push", "insert", "pop", "remove", "clear", "reserve"]
            .contains(&name);
        let writes = SLICE_MUT_METHODS.contains(&name)
            && matches!(self.cx.types.kind(ty), TyKind::Slice(_))
            && ty != Types::STR;
        let used = self.statement != Some(span);
        let sources = self.cx.sources;
        let object = name_at.map(|at| Span::new(span.start, at.start - 1));
        let text = object.map(|at| self.cx.sources.text(at).to_string());
        let error = self.error(
            format!("{what} has no method '{name}'"),
            name_at.unwrap_or(span),
        );
        if let (true, Some(at), Some(text)) = (writes, object, &text) {
            match text.ends_with(']') {
                true => {
                    error
                        .help(format!("{name} changes the elements, so it needs a slice that writes, (&var {text})"))
                        .fix(at, format!("(&var {text})"));
                }
                false => {
                    error.help(format!(
                        "{name} changes the elements, and '{text}' only reads them; make it with &var, as in &var v[..]"
                    ));
                }
            }
        } else if fixed_length {
            error.help("a slice cannot change its length; call it on the Vec the slice comes from");
        } else if let Some(ours) = suggest::method_alias(name, &methods) {
            error.help(format!("Zeru calls it '{ours}'"));
            if let Some(at) = name_at {
                error.fix(at, ours);
            }
        } else if let (Some(near), Some(at), Some(text), true) = (
            suggest::closest(name, &methods).filter(|near| SLICE_MUT_METHODS.contains(near)),
            name_at,
            text,
            used,
        ) {
            let call = format!("{text}.{near}{}", sources.text(Span::new(at.end, span.end)));
            error.help(format!(
                "did you mean '{near}'? It changes {text} in place and returns nothing, so call {call} first, then use {text}"
            ));
        } else {
            suggest::did_you_mean(error, name, &methods, name_at);
        }
    }

    /// An integer's bit method: a count of its bits as a usize, or the
    /// integer with them moved, by an amount for a rotation.
    fn bit_method(&mut self, value: Expr, name: &str, args: &[Expression], span: Span) -> Expr {
        let op = bit_op(name).expect("a bit method");
        let rotates = matches!(op, BitOp::RotateLeft | BitOp::RotateRight);
        let mut values = vec![value];
        match (rotates, args) {
            (true, [amount]) => {
                let checked = self.expr(amount, Some(Types::USIZE));
                values.push(
                    self.coerce_or(checked, Types::USIZE, amount.span, |want, got| {
                        format!("{name} takes the places to move, a {want}, not {got}")
                    }),
                );
            }
            (false, []) => {}
            _ => {
                let wanted = if rotates {
                    "the places to move"
                } else {
                    "nothing"
                };
                self.error(format!("{name} takes {wanted}"), span);
                return self.reject_args(args, span);
            }
        }
        let ty = match rotates || op == BitOp::SwapBytes {
            true => values[0].ty,
            false => Types::USIZE,
        };
        self.mk(ExprKind::Builtin(Builtin::Bits(op), values), ty, span)
    }

    /// Report a `.copy()` of a `ty` that runs a `drop`, which would run once
    /// for each copy.
    pub(super) fn copies_drop(&mut self, ty: Ty, span: Span) -> bool {
        if !self.cx.runs_drop(ty) {
            return false;
        }
        let shown = self.ty(ty);
        self.error(
            format!("Cannot copy {shown}: it runs a drop, or holds a value that does, which both copies would run"),
            span,
        );
        true
    }

    /// `.copy()` on a `(&T)?`: a `T?` holding a copy of what it refers to.
    fn copy_referent(&mut self, scrutinee: Place, reference: Ty, inner: Ty, span: Span) -> Expr {
        self.enter();
        let binding = self.declare("", reference, false, true, span);
        self.leave();
        let pointer = self.mk(ExprKind::Read(Place::Local(binding)), reference, span);
        let referent = Place::Deref(Box::new(pointer));
        let value = match self.cx.owns_heap(inner) {
            true => ExprKind::Copy(referent),
            false => ExprKind::Read(referent),
        };
        let ty = self.cx.types.intern(TyKind::Optional(inner));
        let some = self.mk(
            ExprKind::Some(Box::new(self.mk(value, inner, span))),
            ty,
            span,
        );
        let arms = vec![
            Arm {
                tags: vec![Test::is(1)],
                bindings: vec![(binding, vec![Payload::SomeValue.into()])],
                guard: None,
                body: some,
                span,
            },
            Arm {
                tags: Vec::new(),
                bindings: Vec::new(),
                guard: None,
                body: self.mk(ExprKind::None, ty, span),
                span,
            },
        ];
        self.mk(ExprKind::Match { scrutinee, arms }, ty, span)
    }

    /// `text.name(args)`, a `str` method the prelude writes as
    /// `__zeru_str_<name>`.
    fn str_method(
        &mut self,
        text: Expr,
        name: &str,
        type_args: &[TypeSpec],
        args: &[Expression],
        expected: Option<Ty>,
        span: Span,
    ) -> Expr {
        if name == "parse" {
            return self.parse(text, type_args, args, expected, span);
        }
        let name = match name {
            "split" if args.is_empty() => "split_blank",
            _ => name,
        };
        let def = self.cx.prelude_def(&format!("__zeru_str_{name}"));
        self.call_def(def, Vec::new(), Some(text), args, expected, span)
    }

    /// `s.parse()`: the number type written, as in `s.parse<u8>()`, else
    /// the one the result goes to, else i32, as for a number literal.
    fn parse(
        &mut self,
        text: Expr,
        type_args: &[TypeSpec],
        args: &[Expression],
        expected: Option<Ty>,
        span: Span,
    ) -> Expr {
        let target = match type_args {
            [] => {
                let wanted = self.unwrap_expected(expected).map(|ty| self.resolve(ty));
                wanted.filter(|&ty| self.cx.types.is_number(ty))
            }
            [spec] => Some(self.resolve_type(spec, span)),
            _ => {
                self.error(
                    "parse takes one type argument, the number type to read",
                    span,
                );
                return self.reject_args(args, span);
            }
        };
        if !args.is_empty() {
            self.arity_error("'str.parse'", 0, args, span);
            return self.reject_args(args, span);
        }
        let target = target.unwrap_or(Types::I32);
        let reads = match self.cx.types.kind(target) {
            TyKind::Int(_) => "__zeru_str_parse_int",
            TyKind::F32 | TyKind::F64 => "__zeru_str_parse_float",
            TyKind::Error => return self.reject_args(args, span),
            _ => {
                let shown = self.ty(target);
                self.error(format!("parse reads a number, not {shown}"), span);
                return self.reject_args(args, span);
            }
        };
        let def = self.cx.prelude_def(reads);
        self.call_def(def, vec![target], Some(text), args, expected, span)
    }

    /// A slice of `kind` over all of what `receiver` points at.
    pub(super) fn whole(&mut self, receiver: Expr, kind: TyKind, span: Span) -> Expr {
        let from = self.mk(ExprKind::Int(0), Types::USIZE, span);
        let slice = self.cx.types.intern(kind);
        self.mk(
            ExprKind::Builtin(Builtin::Slice, vec![receiver, from]),
            slice,
            span,
        )
    }

    pub(super) fn address(&mut self, place: Place, ty: Ty, mutable: bool, span: Span) -> Expr {
        let pointer = match mutable {
            true => self.cx.types.intern(TyKind::RefMut(ty)),
            false => self.cx.types.intern(TyKind::Ref(ty)),
        };
        self.note_borrow(&place);
        self.mk(ExprKind::AddressOf(place), pointer, span)
    }

    /// The function `Type.name(..)` calls, a struct's function that takes no
    /// `self`, and the type arguments known for it: all of them, a generic
    /// struct's first, when written as in `Pair.make<i32>(..)`, or else
    /// those of a generic struct, from the type the result goes to.
    fn static_callee(
        &mut self,
        def: DefId,
        type_name: &str,
        name: &str,
        type_args: &[TypeSpec],
        expected: Option<Ty>,
        span: Span,
    ) -> Option<(DefId, Vec<Ty>)> {
        self.cx.check_visible(def, self.scope.module, span);
        let generic = !super::generics_of(self.cx.items.item(def).decl).is_empty();
        let struct_args = if generic && type_args.is_empty() {
            match expected.map(|ty| (ty, self.cx.types.kind(ty).clone())) {
                Some((_, TyKind::Adt(d, args))) if d == def => args,
                Some((ty, _)) if self.cx.types.is_error(ty) => return None,
                _ => {
                    self.error(
                        format!("Cannot tell what {type_name}'s type arguments are here; give the variable a type, as in var x: {type_name}<..> = {type_name}.{name}()"),
                        span,
                    );
                    return None;
                }
            }
        } else {
            Vec::new()
        };
        let Some(method) = self.cx.items.method(def, name) else {
            let shown = self.cx.items.item(def).name.clone();
            self.error(format!("Struct '{shown}' has no method '{name}'"), span);
            return None;
        };
        self.cx.check_visible(method, self.scope.module, span);
        if self
            .cx
            .sig(method)
            .is_some_and(|sig| sig.receiver != Receiver::None)
        {
            let full = self.cx.items.item(method).name.clone();
            self.error(
                format!("'{full}' takes 'self'; call it on a value, as in x.{name}()"),
                span,
            );
            return None;
        }
        let known = self.known_type_args(method, struct_args, type_args, span)?;
        Some((method, known))
    }

    /// The type arguments of `def` known before its call is checked: `known`,
    /// then those written, which must be all the rest.
    fn known_type_args(
        &mut self,
        def: DefId,
        mut known: Vec<Ty>,
        written: &[TypeSpec],
        span: Span,
    ) -> Option<Vec<Ty>> {
        if written.is_empty() {
            return Some(known);
        }
        let wanted = self.cx.sig(def)?.generics.len() - known.len();
        if written.len() != wanted {
            let (full, got) = (self.cx.items.item(def).name.clone(), written.len());
            self.error(
                format!("'{full}' takes {wanted} type argument(s), got {got}"),
                span,
            );
            return None;
        }
        for spec in written {
            known.push(self.resolve_type(spec, span));
        }
        (!known.iter().any(|&ty| self.cx.types.is_error(ty))).then_some(known)
    }

    /// A call to `def`, with the type arguments `known` given, and the others
    /// inferred: from the arguments, then from the type the result goes to,
    /// then from written numbers and `None`, which fit whatever the others
    /// settle.
    fn call_def(
        &mut self,
        def: DefId,
        known: Vec<Ty>,
        receiver: Option<Expr>,
        args: &[Expression],
        expected: Option<Ty>,
        span: Span,
    ) -> Expr {
        let name = self
            .cx
            .items
            .item(def)
            .name
            .rsplit("::")
            .next()
            .unwrap_or_default();
        if self.cx.items.std_module_of(def) == Some("fs") && name == "embed_file" {
            return self.embed_file(args, span);
        }
        if self.cx.items.std_module_of(def) == Some("simd")
            && let Some(op) = super::simd::simd_op(name)
        {
            let name = name.to_string();
            return match self.simd_call(op, &name, args, span) {
                Some((values, ty)) => {
                    self.mk(ExprKind::Builtin(Builtin::Simd(op), values), ty, span)
                }
                None => self.error_expr(span),
            };
        }
        self.inference_root(expected, span, |this| {
            this.generic_call(def, known, receiver, args, expected, span)
        })
    }

    /// `fs::embed_file("path")`: the bytes of the file at `path`, from the
    /// folder of the file that calls it, read while compiling.
    fn embed_file(&mut self, args: &[Expression], span: Span) -> Expr {
        let [arg] = args else {
            self.arity_error("fs::embed_file", 1, args, span);
            return self.reject_args(args, span);
        };
        let ExpressionKind::StringLit(written) = &arg.kind else {
            self.error(
                "fs::embed_file reads its file while compiling, so the path must be written as text",
                arg.span,
            );
            return self.reject_args(args, span);
        };
        let caller = self.cx.sources.path(span).and_then(|file| file.parent());
        let written = std::path::Path::new(std::ffi::OsStr::from_bytes(written));
        let path = caller.unwrap_or(std::path::Path::new("")).join(written);
        let written = written.display();
        match std::fs::read(&path) {
            Ok(bytes) => self.mk(ExprKind::Str(bytes), Types::STR, span),
            Err(error) => {
                let why = error.to_string();
                let why = why
                    .split(" (os error")
                    .next()
                    .unwrap_or_default()
                    .to_lowercase();
                self.error(format!("Cannot embed '{written}': {why}"), arg.span)
                    .label(format!("looked for {}", path.display()));
                self.error_expr(span)
            }
        }
    }

    fn generic_call(
        &mut self,
        def: DefId,
        known: Vec<Ty>,
        receiver: Option<Expr>,
        args: &[Expression],
        expected: Option<Ty>,
        span: Span,
    ) -> Expr {
        let full = self.cx.items.shown(def);
        let Some(sig) = self.cx.sig(def) else {
            return self.error_expr(span);
        };
        let skip = usize::from(receiver.is_some());
        let wanted = sig.params.len() - skip;
        if args.len() != wanted {
            let (params, decl) = self.cx.params_of(def);
            let names: Vec<String> = params[skip..]
                .iter()
                .map(|p| format!("{}: {}", p.name, p.ty))
                .collect();
            let error = self.arity_error(&format!("'{full}'"), wanted, args, span);
            if args.len() < wanted {
                let missing = names[args.len()..].join(", ");
                error
                    .label(format!("missing {missing}"))
                    .help(format!("pass {missing} too"));
            }
            if let Some(decl) = decl {
                error.note(
                    format!("'{full}' is declared here, taking ({})", names.join(", ")),
                    decl,
                );
            }
            return self.reject_args(args, span);
        }
        let mut generics = known;
        for param in &sig.generics[generics.len()..] {
            let var = self.new_var(&param.name, &full, span);
            generics.push(var);
        }
        for _ in &sig.callables {
            let var = self.new_var("a closure", &full, span);
            generics.push(var);
        }
        let params = self.cx.types.subst_all(&sig.params[skip..], &generics);
        let ret = self.cx.types.subst(sig.ret, &generics);

        let callable = |at: usize| sig.callables.iter().find(|c| c.param == at + skip);
        let (closures, plain): (Vec<usize>, Vec<usize>) =
            (0..args.len()).partition(|&at| callable(at).is_some());
        let (late, early): (Vec<usize>, Vec<usize>) =
            plain.into_iter().partition(|&at| written_value(&args[at]));
        let mut checked: Vec<Option<Expr>> = (0..args.len()).map(|_| None).collect();
        let bare: Vec<Option<u32>> = sig.params[skip..]
            .iter()
            .map(|&ty| match *self.cx.types.kind(ty) {
                TyKind::Param(param) => Some(param),
                _ => None,
            })
            .collect();
        let shared = |at: usize, given: &[usize]| {
            let param = bare[at]?;
            let j = *given.iter().find(|&&j| bare[j] == Some(param))?;
            Some((&sig.generics[param as usize].name, &args[j], j + skip))
        };
        let mut given = Vec::new();
        for at in early {
            let (errors, same) = (self.cx.errors.len(), shared(at, &given));
            checked[at] = Some(self.argument(&args[at], params[at], def, at + skip, same));
            if self.cx.errors.len() == errors {
                given.push(at);
            }
        }
        let (ready, closures): (Vec<usize>, Vec<usize>) = closures.into_iter().partition(|&at| {
            let callable = callable(at).expect("partitioned above");
            callable.params.iter().all(|&param| {
                let param = self.cx.types.subst(param, &generics);
                let param = self.resolve(param);
                !self.cx.types.contains_var(param)
            })
        });
        // A bare generic result may itself be optional. Only propagate
        // a known collection shape before checking the closure.
        if !ready.is_empty()
            && let Some(wanted) = self.unwrap_expected(expected)
            && matches!(self.cx.types.kind(ret), TyKind::Vec(_))
        {
            self.fits(wanted, ret, false);
        }
        for at in ready {
            let callable = callable(at).expect("partitioned above").clone();
            checked[at] = Some(self.callable_argument(&args[at], &callable, &generics, def));
        }
        if let Some(expected) = expected {
            let none = late
                .iter()
                .any(|&at| matches!(args[at].kind, ExpressionKind::None));
            let returned = self.resolve(ret);
            let expected = match self.wrapper(Some(returned)) {
                None if !none => self
                    .unwrap_expected(Some(expected))
                    .expect("an expected type"),
                _ => expected,
            };
            self.fits(expected, ret, false);
            given.clear();
        }
        for at in late {
            let (errors, same) = (self.cx.errors.len(), shared(at, &given));
            checked[at] = Some(self.argument(&args[at], params[at], def, at + skip, same));
            if self.cx.errors.len() == errors {
                given.push(at);
            }
        }
        for at in closures {
            let callable = callable(at).expect("partitioned above").clone();
            checked[at] = Some(self.callable_argument(&args[at], &callable, &generics, def));
        }

        let Some(id) = self.call_instance(def, generics, span) else {
            return self.error_expr(span);
        };
        let mut values: Vec<Expr> = receiver.into_iter().collect();
        values.extend(checked.into_iter().map(Option::unwrap));
        self.mk(ExprKind::Call(id, values), ret, span)
    }

    /// The argument for the `fn(..)` parameter `callable` of `def`: a
    /// closure checked against what the parameter takes and returns, or a
    /// closure or function that fits it. Its type becomes the parameter's.
    fn callable_argument(
        &mut self,
        arg: &Expression,
        callable: &super::Callable,
        generics: &[Ty],
        def: DefId,
    ) -> Expr {
        let wanted: Vec<Ty> = callable
            .params
            .iter()
            .map(|&param| {
                let param = self.cx.types.subst(param, generics);
                self.resolve(param)
            })
            .collect();
        let ret = self.cx.types.subst(callable.ret, generics);
        let ret = self.resolve(ret);
        let errors = self.cx.errors.len();
        let value = match &arg.kind {
            ExpressionKind::Closure(closure) => {
                self.closure(closure, Some((wanted.clone(), ret)), arg.span, None)
            }
            _ => self.value(arg, None),
        };
        if self.cx.types.is_error(value.ty) || self.cx.errors.len() > errors {
            let sort_by = def == self.cx.prelude_def("__zeru_vec_sort_by");
            if let Some(error) = self.cx.errors.last_mut()
                && sort_by
                && error.message.starts_with("This closure must return bool")
            {
                error.fix = None;
                error.help("sort_by wants whether a goes before b, as a < b; to sort by one value of each element, sort_by_key");
            }
            return self.error_expr(arg.span);
        }
        let fits = match self.cx.types.closure_sig(value.ty) {
            Some((params, returns)) => {
                params.len() == wanted.len()
                    && params
                        .iter()
                        .zip(&wanted)
                        .all(|(&p, &w)| self.fits(w, p, true))
                    && self.fits(ret, returns, false)
            }
            None => false,
        };
        if !fits {
            let callee = self.cx.items.shown(def);
            let name = self.cx.params_of(def).0[callable.param].name.clone();
            let shown: Vec<String> = wanted.iter().map(|&ty| self.ty(ty)).collect();
            let returns = match self.resolve(ret) {
                ty if ty == Types::VOID => String::new(),
                ty => format!(" {}", self.ty(ty)),
            };
            let got = self.ty(value.ty);
            self.error(
                format!(
                    "'{callee}' takes '{name}' as fn({}){returns}, but this is {got}",
                    shown.join(", ")
                ),
                arg.span,
            )
            .label(format!("this is {got}"));
            return self.error_expr(arg.span);
        }
        self.fits(generics[callable.generic], value.ty, true);
        let returned = self.cx.types.closure_sig(value.ty).map(|(_, ret)| ret);
        if returned == Some(Types::VOID) && callable.ret != Types::VOID {
            let kept = self.cx.sig(def).map_or(Types::VOID, |sig| sig.ret);
            let kept = self.cx.types.subst(kept, generics);
            let kept = self.resolve(kept);
            if super::closure::holds(&self.cx.types, kept, &|ty| ty == Types::VOID) {
                let callee = self.cx.items.shown(def);
                self.error(
                    format!("This closure returns nothing, but '{callee}' keeps what it returns"),
                    arg.span,
                )
                .help("return a value from it, or run it on each element with a for loop");
                return self.error_expr(arg.span);
            }
        }
        value
    }

    /// The argument for parameter `at` of `def`, going where `param` is
    /// wanted, its type parameter, if it is one alone, already given by
    /// the argument `same` for another parameter.
    fn argument(
        &mut self,
        arg: &Expression,
        param: Ty,
        def: DefId,
        at: usize,
        same: Option<(&String, &Expression, usize)>,
    ) -> Expr {
        let value = self.value(arg, Some(param));
        let value = match self.coerce(value, param) {
            Ok(value) => value,
            Err(value) => {
                let text = self.cx.sources.text(arg.span);
                let char = text.starts_with('\'');
                let byte = ((value.ty == Types::U8 || char)
                    && def == self.cx.prelude_def("__zeru_str_contains"))
                .then(|| match char {
                    true => text.to_string(),
                    false => super::body::operand(text),
                });
                let callee = self.cx.items.shown(def);
                let (params, decl) = self.cx.params_of(def);
                let name = |at: usize| params.get(at).map_or("", |p| p.name.as_str());
                let want = self.ty(param);
                let error = self.mismatch(&value, param, arg.span, |want, got| match same {
                    Some((ty, _, other)) => {
                        let (a, b) = (name(other.min(at)), name(other.max(at)));
                        let (this, other) = (name(at), name(other));
                        format!(
                            "'{callee}' takes '{a}' and '{b}' as one type {ty}, but '{this}' is {got} and '{other}' is {want}"
                        )
                    }
                    None => format!("'{callee}' takes '{}' as {want}, but this is {got}", name(at)),
                });
                match (same, decl) {
                    (Some((ty, other, _)), _) => {
                        error.note(format!("this makes {ty} {want}"), other.span)
                    }
                    (None, Some(decl)) => {
                        error.note(format!("'{}' is declared here", name(at)), decl)
                    }
                    (None, None) => error,
                };
                if let Some(text) = byte {
                    error
                        .help("contains looks for text, on bytes too; to look for this byte, write it as text")
                        .fix(arg.span, format!("{text} as str"));
                }
                value
            }
        };
        let mut value = value;
        let param = self.resolve(param);
        if self.cx.types.referent(param).is_none() {
            self.consume(&mut value);
        }
        value
    }

    fn variant(
        &mut self,
        def: DefId,
        owner: &str,
        variant: &str,
        args: &[Expression],
        span: Span,
    ) -> Expr {
        self.cx.check_visible(def, self.scope.module, span);
        let path = format!("{owner}::{variant}");
        let variants = self.cx.variants_of(def);
        let ty = self.cx.types.intern(TyKind::Adt(def, Vec::new()));
        let Some(index) = variants.iter().position(|(v, _)| v == variant) else {
            self.error(format!("Enum '{owner}' has no variant '{variant}'"), span);
            return self.reject_args(args, span);
        };
        let fields = variants[index].1.clone();
        if args.len() != fields.len() {
            self.error(
                format!(
                    "'{path}' carries {} value(s), got {}",
                    fields.len(),
                    args.len()
                ),
                span,
            );
            self.check_args_only(args);
            return self.mk(
                ExprKind::Variant(index as u32, Vec::new()),
                Types::ERROR,
                span,
            );
        }
        let mut values = Vec::new();
        for (arg, &field) in args.iter().zip(&fields) {
            let value = self.expr(arg, Some(field));
            let mut value = self.coerce_or(value, field, arg.span, |want, got| {
                format!("'{path}' takes {want} here, got {got}")
            });
            self.consume(&mut value);
            values.push(value);
        }
        self.mk(ExprKind::Variant(index as u32, values), ty, span)
    }

    /// `Ok()`, the success of a `!` function, which has no value to give; a
    /// value goes into a `T!` by itself.
    fn ok(&mut self, args: &[Expression], expected: Option<Ty>, span: Span) -> Expr {
        if let (Some(ret), []) = (expected, args)
            && self.cx.types.is_unit_result(ret)
        {
            return self.unit_ok(ret, span);
        }
        if expected.is_some_and(|ty| self.open(ty, span)) {
            return self.error_expr(span);
        }
        let message = match args {
            [] => "Ok() is the success of a ! function, which has no value to give",
            _ => "Write the value itself, not Ok(..): it becomes a T! wherever one is wanted",
        };
        let sources = self.cx.sources;
        let error = self.error(message, span);
        if let [inner] = args {
            error
                .help("drop the Ok")
                .fix(span, sources.text(inner.span));
        }
        self.reject_args(args, span)
    }

    fn err(&mut self, args: &[Expression], expected: Option<Ty>, span: Span) -> Expr {
        let [arg] = args else {
            self.error("Err() takes exactly one argument, the error", span);
            return self.reject_args(args, span);
        };
        if expected.is_some_and(|ty| self.cx.types.is_error(ty)) {
            return self.reject_args(args, span);
        }
        let Some((ty, err)) = expected.and_then(|ty| match self.cx.types.kind(ty) {
            TyKind::Result(_) => Some((ty, Types::I32)),
            _ => None,
        }) else {
            self.expr(arg, None);
            self.error(
                "Err() needs a T! to be part of; give it one, as in var r: i32! = Err(1)",
                span,
            );
            return self.error_expr(span);
        };
        let value = self.expr(arg, Some(err));
        let value = self.coerce_or(value, err, span, |want, got| {
            format!(
                "Err() takes an error code, {}, but this is {got}",
                crate::errors::with_article(want)
            )
        });
        self.mk(ExprKind::Err(Box::new(value)), ty, span)
    }

    fn vec_static(
        &mut self,
        owner: &str,
        name: &str,
        type_args: &[TypeSpec],
        args: &[Expression],
        mut expected: Option<Ty>,
        span: Span,
    ) -> Expr {
        match type_args {
            [] => {}
            [elem] => {
                let elem = self.resolve_type(elem, span);
                expected = Some(self.cx.intern_or_error(TyKind::Vec(elem), &[elem]));
            }
            _ => {
                self.error(
                    format!("'Vec' takes 1 type argument(s), got {}", type_args.len()),
                    span,
                );
                return self.reject_args(args, span);
            }
        }
        if !matches!(name, "new" | "with_capacity") {
            self.error(format!("{owner} has no function '{name}'"), span)
                .help(format!(
                    "make one with {owner}.new() and add to it with extend"
                ));
            return self.reject_args(args, span);
        }
        let (ty, elem) = match expected.map(|ty| (ty, self.cx.types.kind(ty).clone())) {
            Some((ty, TyKind::Vec(elem))) => (ty, elem),
            Some((ty, _)) if self.cx.types.is_error(ty) => {
                return self.reject_args(args, span);
            }
            _ => {
                self.error("Cannot tell what this Vec holds", span)
                    .help(format!("name the element type, as in Vec.{name}<i32>()"));
                return self.reject_args(args, span);
            }
        };
        let builtin = match name {
            "new" => Builtin::VecNew,
            _ => Builtin::VecWithCapacity,
        };
        let values = self.vec_args(name, elem, args, span);
        self.mk(ExprKind::Builtin(builtin, values), ty, span)
    }

    fn vec_args(&mut self, name: &str, elem: Ty, args: &[Expression], span: Span) -> Vec<Expr> {
        let arity = match name {
            "with_capacity" | "push" | "get" | "remove" | "reserve" => 1,
            "insert" => 2,
            _ => 0,
        };
        let vec = self.cx.types.intern(TyKind::Vec(elem));
        let owner = self.ty(vec);
        if args.len() != arity {
            self.arity_error(&format!("{owner}.{name}()"), arity, args, span);
            self.check_args_only(args);
            return Vec::new();
        }
        let mut values = Vec::new();
        for (at, arg) in args.iter().enumerate() {
            let is_item = matches!(name, "push" | "insert") && at == arity - 1;
            if is_item {
                let value = self.expr(arg, Some(elem));
                let mut value = self.coerce_or(value, elem, span, |want, got| {
                    format!("{owner}.{name}() expects {want}, got {got}")
                });
                self.consume(&mut value);
                values.push(value);
            } else {
                let value = self.expr(arg, Some(Types::USIZE));
                if value.ty != Types::USIZE && !self.cx.types.is_error(value.ty) {
                    self.error(
                        format!("{owner}.{name}() index or count must be usize"),
                        span,
                    );
                }
                values.push(value);
            }
        }
        values
    }

    fn vec_method(
        &mut self,
        name: &str,
        elem: Ty,
        receiver: Expr,
        args: &[Expression],
        name_at: Option<Span>,
        span: Span,
    ) -> Expr {
        let Some(&(_, builtin)) = VEC_BUILTINS.iter().find(|(known, _)| *known == name) else {
            self.check_args_only(args);
            let vec = self.cx.types.intern(TyKind::Vec(elem));
            self.no_method(vec, name, name_at, span);
            return self.error_expr(span);
        };
        let mut values = vec![receiver];
        values.extend(self.vec_args(name, elem, args, span));
        let ty = match builtin {
            Builtin::Len | Builtin::VecCapacity => Types::USIZE,
            Builtin::VecIsEmpty => Types::BOOL,
            Builtin::VecRemove => elem,
            Builtin::VecGet => {
                let reference = self.cx.types.intern(TyKind::Ref(elem));
                self.cx.types.intern(TyKind::Optional(reference))
            }
            Builtin::VecPop => self.cx.types.intern(TyKind::Optional(elem)),
            _ => Types::VOID,
        };
        self.mk(ExprKind::Builtin(builtin, values), ty, span)
    }

    fn fallible_method(
        &mut self,
        name: &str,
        place: Place,
        ty: Ty,
        object_span: Span,
        args: &[Expression],
        span: Span,
    ) -> Option<Expr> {
        let (builtin, result) = match (self.cx.types.kind(ty).clone(), name) {
            (TyKind::Optional(_), "is_some") => (Builtin::IsSome, Types::BOOL),
            (TyKind::Optional(_), "is_none") => (Builtin::IsNone, Types::BOOL),
            (TyKind::Result(..), "is_ok") => (Builtin::IsOk, Types::BOOL),
            (TyKind::Result(..), "is_err") => (Builtin::IsErr, Types::BOOL),
            (TyKind::Optional(inner) | TyKind::Result(inner), "unwrap") => (Builtin::Unwrap, inner),
            (TyKind::Result(_), "unwrap_err") => (Builtin::UnwrapErr, Types::I32),
            _ => return None,
        };
        if !args.is_empty() {
            self.error(format!("{name}() takes exactly 0 arguments"), span);
        }
        let mut value = self.mk(ExprKind::Read(place), ty, object_span);
        if builtin == Builtin::Unwrap {
            self.consume(&mut value);
        }
        Some(self.mk(ExprKind::Builtin(builtin, vec![value]), result, span))
    }

    /// `print("x is {}", x)`: a literal format with one `{}` per printable
    /// value.
    fn print(&mut self, name: &str, args: &[Expression], span: Span) -> Expr {
        let Some((pieces, values)) = self.format(name, args, span) else {
            return self.error_expr(span);
        };
        let to = match name.starts_with('e') {
            true => Sink::Err,
            false => Sink::Out,
        };
        self.print_values(to, name.ends_with("ln"), pieces, values, span)
    }

    /// `format("x is {}", x)`: the text print would write, as a String,
    /// written to a stream in a local of its own.
    fn format_call(&mut self, args: &[Expression], span: Span) -> Expr {
        let Some((pieces, values)) = self.format("format", args, span) else {
            return self.error_expr(span);
        };
        let stream = self.cx.prelude_type("OutStream");
        self.enter();
        let out = self.declare("", stream, true, false, span);
        let open = self.cx.prelude_fn("__zeru_text_stream");
        let opened = self.mk(ExprKind::Call(open, Vec::new()), stream, span);
        let written = self.print_values(Sink::Text(out), false, pieces, values, span);
        let pointer = self.cx.types.intern(TyKind::RefMut(stream));
        let address = self.mk(ExprKind::AddressOf(Place::Local(out)), pointer, span);
        let take = self.cx.prelude_fn("__zeru_stream_text");
        let text = self.mk(ExprKind::Call(take, vec![address]), Types::STRING, span);
        self.leave();
        let stmts = [
            StmtKind::Let(out, opened),
            StmtKind::Expr(written),
            StmtKind::Expr(text),
        ]
        .map(|kind| Stmt { kind, span })
        .into();
        self.mk(ExprKind::Block(Block { stmts }), Types::STRING, span)
    }

    /// Write `values` between `pieces`. Numbers, bools and text are written
    /// as they are; a list, a tuple, an optional or a result part by part,
    /// its text quoted.
    fn print_values(
        &mut self,
        to: Sink,
        newline: bool,
        pieces: Vec<Vec<u8>>,
        values: Vec<Expr>,
        span: Span,
    ) -> Expr {
        if values.iter().all(|value| self.plain_print(value.ty)) {
            self.cx.note_print(newline, &pieces, &values);
            let kind = ExprKind::Print {
                to,
                newline,
                pieces,
                values,
            };
            return self.mk(kind, Types::VOID, span);
        }
        self.enter();
        let mut stmts = Vec::new();
        let mut parts = Vec::new();
        for value in values {
            let ty = value.ty;
            let place = match value.kind {
                ExprKind::Read(place) if stable(&place) => place,
                ExprKind::Read(place) => {
                    let address = self.address(place, ty, false, span);
                    let held = self.declare("", address.ty, false, false, span);
                    let pointer = self.mk(ExprKind::Read(Place::Local(held)), address.ty, span);
                    stmts.push(Stmt {
                        kind: StmtKind::Let(held, address),
                        span,
                    });
                    Place::Deref(Box::new(pointer))
                }
                _ => {
                    let held = self.declare("", ty, false, false, span);
                    stmts.push(Stmt {
                        kind: StmtKind::Let(held, value),
                        span,
                    });
                    Place::Local(held)
                }
            };
            parts.push((place, ty));
        }
        let mut pieces = pieces.into_iter();
        for (place, ty) in parts {
            let piece = pieces.next().unwrap_or_default();
            if self.plain_print(ty) {
                let value = self.mk(ExprKind::Read(place), ty, span);
                stmts.push(self.write(to, false, vec![piece, Vec::new()], vec![value], span));
                continue;
            }
            stmts.push(self.write(to, false, vec![piece], Vec::new(), span));
            self.show(place, ty, false, to, &mut stmts, span);
        }
        let last = pieces.next().unwrap_or_default();
        stmts.push(self.write(to, newline, vec![last], Vec::new(), span));
        self.leave();
        self.mk(ExprKind::Block(Block { stmts }), Types::VOID, span)
    }

    /// A statement writing `values` between `pieces`, and a line break
    /// after when `newline`.
    fn write(
        &mut self,
        to: Sink,
        newline: bool,
        pieces: Vec<Vec<u8>>,
        values: Vec<Expr>,
        span: Span,
    ) -> Stmt {
        self.cx.note_print(newline, &pieces, &values);
        let kind = ExprKind::Print {
            to,
            newline,
            pieces,
            values,
        };
        Stmt {
            kind: StmtKind::Expr(self.mk(kind, Types::VOID, span)),
            span,
        }
    }

    /// Whether a value of `ty` is written by one `Print` as it is.
    fn plain_print(&self, ty: Ty) -> bool {
        let types = &self.cx.types;
        types.is_number(ty) || ty == Types::BOOL || ty == Types::STR || types.is_error(ty)
    }

    /// Whether `print` can write a value of `ty`.
    fn printable(&self, ty: Ty) -> bool {
        match self.cx.types.kind(ty) {
            _ if ty == Types::STRING || self.plain_print(ty) => true,
            TyKind::Vec(part)
            | TyKind::Array(part, _)
            | TyKind::Slice(part)
            | TyKind::SliceMut(part)
            | TyKind::Optional(part)
            | TyKind::Result(part)
            | TyKind::Ref(part)
            | TyKind::RefMut(part) => self.printable(*part),
            TyKind::Tuple(parts) => parts.iter().all(|&part| self.printable(part)),
            _ => false,
        }
    }

    /// Statements in `out` writing the value at `place`: lists as `[1, 2]`,
    /// tuples as `(1, 2)`, an optional as its value or `None`, a result as
    /// its value or `Err(code)`, and text in quotes when `quoted`.
    fn show(
        &mut self,
        place: Place,
        ty: Ty,
        quoted: bool,
        to: Sink,
        out: &mut Vec<Stmt>,
        span: Span,
    ) {
        let text = |bytes: &[u8]| bytes.to_vec();
        match self.cx.types.kind(ty).clone() {
            TyKind::Ref(inner) | TyKind::RefMut(inner) => {
                let pointer = self.mk(ExprKind::Read(place), ty, span);
                self.show(
                    Place::Deref(Box::new(pointer)),
                    inner,
                    quoted,
                    to,
                    out,
                    span,
                );
            }
            _ if ty == Types::STRING || ty == Types::STR => {
                let read = self.mk(ExprKind::Read(place), ty, span);
                let value = match ty == Types::STRING {
                    true => self.view(read),
                    false => read,
                };
                let value = match quoted {
                    true => {
                        let function = self.cx.prelude_fn("__zeru_quoted");
                        let quoted =
                            self.mk(ExprKind::Call(function, vec![value]), Types::STRING, span);
                        self.view(quoted)
                    }
                    false => value,
                };
                out.push(self.write(to, false, vec![Vec::new(), Vec::new()], vec![value], span));
            }
            TyKind::Vec(item)
            | TyKind::Array(item, _)
            | TyKind::Slice(item)
            | TyKind::SliceMut(item) => {
                out.push(self.write(to, false, vec![text(b"[")], Vec::new(), span));
                let index = self.declare("", Types::USIZE, false, false, span);
                let view = self.cx.owns_heap(item);
                let var = self.declare("", item, false, view, span);
                let read = self.mk(ExprKind::Read(Place::Local(index)), Types::USIZE, span);
                let zero = self.mk(ExprKind::Int(0), Types::USIZE, span);
                let cond = self.mk(
                    ExprKind::Binary(BinOp::Gt, Box::new(read), Box::new(zero)),
                    Types::BOOL,
                    span,
                );
                let comma = self.write(to, false, vec![text(b", ")], Vec::new(), span);
                let mut stmts = vec![Stmt {
                    kind: StmtKind::If {
                        cond,
                        then: Block { stmts: vec![comma] },
                        otherwise: None,
                    },
                    span,
                }];
                self.show(Place::Local(var), item, true, to, &mut stmts, span);
                out.push(Stmt {
                    kind: StmtKind::ForEach {
                        index: Some(index),
                        walks: vec![Walk {
                            seq: place,
                            var,
                            unpack: None,
                        }],
                        body: Block { stmts },
                        within: span,
                    },
                    span,
                });
                out.push(self.write(to, false, vec![text(b"]")], Vec::new(), span));
            }
            TyKind::Tuple(parts) => {
                out.push(self.write(to, false, vec![text(b"(")], Vec::new(), span));
                for (at, &part) in parts.iter().enumerate() {
                    if at > 0 {
                        out.push(self.write(to, false, vec![text(b", ")], Vec::new(), span));
                    }
                    let field = Place::Field(Box::new(place.clone()), at as u32);
                    self.show(field, part, true, to, out, span);
                }
                let close = if parts.len() == 1 {
                    text(b",)")
                } else {
                    text(b")")
                };
                out.push(self.write(to, false, vec![close], Vec::new(), span));
            }
            TyKind::Optional(inner) | TyKind::Result(inner) => {
                let optional = matches!(self.cx.types.kind(ty), TyKind::Optional(_));
                let value = self.declare("", inner, false, true, span);
                let mut stmts = Vec::new();
                self.show(Place::Local(value), inner, quoted, to, &mut stmts, span);
                let payload = match optional {
                    true => Payload::SomeValue,
                    false => Payload::OkValue,
                };
                let shown = self.mk(ExprKind::Block(Block { stmts }), Types::VOID, span);
                let mut arms = vec![Arm {
                    tags: vec![Test::is(1)],
                    bindings: vec![(value, vec![payload.into()])],
                    guard: None,
                    body: shown,
                    span,
                }];
                let (tags, bindings, written) = match optional {
                    true => {
                        let none = self.write(to, false, vec![text(b"None")], Vec::new(), span);
                        (Vec::new(), Vec::new(), none)
                    }
                    false => {
                        let code = self.declare("", Types::I32, false, true, span);
                        let read = self.mk(ExprKind::Read(Place::Local(code)), Types::I32, span);
                        let pieces = vec![text(b"Err("), text(b")")];
                        let err = self.write(to, false, pieces, vec![read], span);
                        (
                            vec![Test::is(0)],
                            vec![(code, vec![Payload::ErrValue.into()])],
                            err,
                        )
                    }
                };
                let body = Block {
                    stmts: vec![written],
                };
                arms.push(Arm {
                    tags,
                    bindings,
                    guard: None,
                    body: self.mk(ExprKind::Block(body), Types::VOID, span),
                    span,
                });
                let matched = self.mk(
                    ExprKind::Match {
                        scrutinee: place,
                        arms,
                    },
                    Types::VOID,
                    span,
                );
                out.push(Stmt {
                    kind: StmtKind::Expr(matched),
                    span,
                });
            }
            _ => {
                let read = self.mk(ExprKind::Read(place), ty, span);
                out.push(self.write(to, false, vec![Vec::new(), Vec::new()], vec![read], span));
            }
        }
    }

    /// `replace(&var place, value)`: `value` put in `place`, and what was
    /// there before given back.
    fn replace(&mut self, args: &[Expression], span: Span) -> Expr {
        let [place, value] = args else {
            self.error(
                "replace takes a &var to a place and the value to put there",
                span,
            );
            return self.reject_args(args, span);
        };
        let target = self.expr(place, None);
        let pointer = self.resolve(target.ty);
        let TyKind::RefMut(ty) = *self.cx.types.kind(pointer) else {
            if !self.cx.types.is_error(pointer) {
                let got = self.ty(pointer);
                self.error(
                    format!("replace takes a &var to the place it changes, got {got}"),
                    place.span,
                );
            }
            self.expr(value, None);
            return self.error_expr(span);
        };
        let new = self.expr(value, Some(ty));
        let mut new = self.coerce_or(new, ty, value.span, |want, got| {
            format!("replace puts {want} in the place, got {got}")
        });
        self.consume(&mut new);
        let address = match target.kind {
            ExprKind::AddressOf(_) => target,
            _ => self.mk(
                ExprKind::AddressOf(Place::Deref(Box::new(target))),
                pointer,
                place.span,
            ),
        };
        self.mk(
            ExprKind::Builtin(Builtin::Replace, vec![address, new]),
            ty,
            span,
        )
    }

    /// `assert(cond)`, or `assert(cond, "format", values..)` with a message
    /// to print when `cond` is false.
    fn assert(&mut self, args: &[Expression], span: Span) -> Expr {
        let Some((cond, message)) = args.split_first() else {
            self.error("assert takes a condition, then maybe a message", span);
            return self.error_expr(span);
        };
        let cond = self.condition(cond, "assert takes a bool, got ");
        let message = match message {
            [] => None,
            _ => match self.format("print", message, span) {
                Some((pieces, values)) => Some(Box::new(self.print_values(
                    Sink::Err,
                    true,
                    pieces,
                    values,
                    span,
                ))),
                None => return self.error_expr(span),
            },
        };
        if matches!(cond.kind, ExprKind::Bool(false)) {
            self.diverges = true;
        }
        self.cx.prints.bytes = true;
        let kind = ExprKind::Assert {
            cond: Box::new(cond),
            message,
        };
        self.mk(kind, Types::VOID, span)
    }

    /// A format string literal and the values for its `{}`, checked.
    fn format(
        &mut self,
        name: &str,
        args: &[Expression],
        span: Span,
    ) -> Option<(Vec<Vec<u8>>, Vec<Expr>)> {
        let Some((format, values)) = args.split_first() else {
            self.error(format!("{name} takes a format string first"), span);
            return None;
        };
        let ExpressionKind::StringLit(text) = &format.kind else {
            self.error(
                format!("The format must be a string literal, as in {name}(\"{{}}\", x)"),
                format.span,
            );
            self.check_args_only(values);
            return None;
        };
        let (pieces, specs) = match format_pieces(text) {
            Err(message) => {
                let source = self.cx.sources.text(format.span);
                let spec = source.match_indices("{:").find_map(|(at, _)| {
                    let end = at + source[at..].find('}')? + 1;
                    let span = Span::new(format.span.start + at, format.span.start + end);
                    format_pieces(&source.as_bytes()[at..end])
                        .is_err()
                        .then_some(span)
                });
                self.error(message, spec.unwrap_or(format.span));
                (Vec::new(), Vec::new())
            }
            Ok((pieces, _)) if pieces.len() - 1 != values.len() => {
                self.error(
                    format!(
                        "The format has {} '{{}}' but {} value(s) follow it",
                        pieces.len() - 1,
                        values.len()
                    ),
                    span,
                );
                (Vec::new(), Vec::new())
            }
            Ok(parts) => parts,
        };
        let mut checked = Vec::new();
        for (at, value) in values.iter().enumerate() {
            let value = self.expr(value, None);
            let value = match self.cx.types.kind(value.ty) {
                TyKind::Ref(_) | TyKind::RefMut(_) => {
                    let (ty, span) = (value.ty, value.span);
                    let (place, ty) = self.deref(Place::Temp(Box::new(value)), ty, span);
                    self.mk(ExprKind::Read(place), ty, span)
                }
                _ => value,
            };
            let mut value = if value.ty == Types::STRING {
                self.view(value)
            } else {
                value
            };
            let is_open = self.open(value.ty, value.span);
            value.ty = self.resolve(value.ty);
            if !is_open && !self.printable(value.ty) {
                let shown = self.ty(value.ty);
                self.error(
                    format!("Cannot {verb} {shown}: {name} takes numbers, bools, text, and lists, tuples, optionals and results of them", verb = name.trim_end_matches("ln").trim_start_matches('e')),
                    value.span,
                );
            }
            let value = match specs.get(at) {
                Some(Some(spec)) if *spec != Spec::default() => self.formatted(value, *spec),
                _ => value,
            };
            checked.push(value);
        }
        Some((pieces, checked))
    }

    /// The text `spec` makes of `value`, a number, a bool or text, from the
    /// prelude's `__zeru_format_*`.
    fn formatted(&mut self, value: Expr, spec: Spec) -> Expr {
        let span = value.span;
        let ty = value.ty;
        let int = self.cx.types.as_int(ty);
        let float = self.cx.types.is_float(ty);
        let mistake = match () {
            _ if self.cx.types.is_error(ty) => return value,
            _ if int.is_none() && !float && ty != Types::BOOL && ty != Types::STR => {
                let shown = self.ty(ty);
                Some(format!(
                    "A format spec applies to a number, a bool or text, not {shown}"
                ))
            }
            _ if spec.radix.is_some() && int.is_none() => {
                Some("Only an integer is written in another base".to_string())
            }
            _ if spec.precision.is_some() && !float => {
                Some("Only a float is written with a number of decimals".to_string())
            }
            _ if spec.zero && int.is_none() && !float => {
                Some("Only a number is padded with zeros".to_string())
            }
            _ => None,
        };
        if let Some(message) = mistake {
            self.error(message, span);
            return self.error_expr(span);
        }
        let int_expr = |this: &Self, number: i128, ty: Ty| this.mk(ExprKind::Int(number), ty, span);
        let flag = |this: &Self, on: bool| this.mk(ExprKind::Bool(on), Types::BOOL, span);
        let align = spec.align.unwrap_or(match int.is_some() || float {
            true => b'>',
            false => b'<',
        });
        let i64_ty = self.cx.types.int(crate::ty::IntTy::I64);
        let padding = [
            int_expr(self, i128::from(spec.fill.unwrap_or(b' ')), Types::U8),
            int_expr(self, i128::from(align), Types::U8),
            flag(self, spec.zero),
            int_expr(self, spec.width as i128, Types::USIZE),
        ];
        let (name, mut args) = match int {
            Some(int) => {
                let (radix, upper) = spec.radix.unwrap_or((10, false));
                let bits = radix != 10 && int.signed();
                let value = match bits {
                    true => {
                        let unsigned = self.cx.types.int(int.unsigned());
                        self.mk(ExprKind::Cast(Box::new(value)), unsigned, span)
                    }
                    false => value,
                };
                let wide = self.mk(ExprKind::Cast(Box::new(value)), i64_ty, span);
                let args = vec![
                    wide,
                    flag(self, bits || !int.signed()),
                    int_expr(self, i128::from(radix), Types::U64),
                    flag(self, upper),
                ];
                ("__zeru_format_int", args)
            }
            None if float => {
                let precision = spec.precision.map_or(-1, |p| p as i128);
                let wide = self.mk(ExprKind::Cast(Box::new(value)), Types::F64, span);
                let args = vec![
                    wide,
                    flag(self, ty == Types::F32),
                    int_expr(self, precision, i64_ty),
                ];
                ("__zeru_format_float", args)
            }
            None => {
                let text = match ty == Types::BOOL {
                    true => {
                        let shown = self.cx.prelude_fn("__zeru_bool_text");
                        self.mk(ExprKind::Call(shown, vec![value]), Types::STR, span)
                    }
                    false => value,
                };
                ("__zeru_pad", vec![text])
            }
        };
        args.extend(padding);
        let function = self.cx.prelude_fn(name);
        let text = self.mk(ExprKind::Call(function, args), Types::STRING, span);
        self.view(text)
    }

    fn slot_builtin(&mut self, name: &str, args: &[Expression], span: Span) -> Option<Expr> {
        let builtin = match name {
            "__zeru_slot_put" => Builtin::SlotPut,
            "__zeru_slot_take" => Builtin::SlotTake,
            "__zeru_slot_ref" => Builtin::SlotRef,
            "__zeru_needs_drop" => Builtin::NeedsDrop,
            _ => return None,
        };
        let arity = match builtin {
            Builtin::NeedsDrop => 1,
            Builtin::SlotPut => 3,
            _ => 2,
        };
        if args.len() != arity {
            self.arity_error(name, arity, args, span);
            return Some(self.reject_args(args, span));
        }
        let mut_vec = !matches!(builtin, Builtin::SlotRef | Builtin::NeedsDrop);
        let Some((vec, elem)) = self.slot_vec(&args[0], mut_vec, span) else {
            return Some(self.reject_args(&args[1..], span));
        };
        let mut values = vec![vec];
        if arity >= 2 {
            values.push(self.expr(&args[1], Some(Types::USIZE)));
        }
        if builtin == Builtin::SlotPut {
            let value = self.expr(&args[2], Some(elem));
            let mut value = self.coerce_or(value, elem, args[2].span, |want, got| {
                format!("{name} expects {want}, got {got}")
            });
            self.consume(&mut value);
            values.push(value);
        }
        let ty = match builtin {
            Builtin::SlotTake => elem,
            Builtin::SlotRef => self.cx.types.intern(TyKind::Ref(elem)),
            Builtin::NeedsDrop => Types::BOOL,
            _ => Types::VOID,
        };
        Some(self.mk(ExprKind::Builtin(builtin, values), ty, span))
    }

    fn slot_vec(&mut self, arg: &Expression, mutable: bool, span: Span) -> Option<(Expr, Ty)> {
        let vec = self.expr(arg, None);
        let ty = vec.ty;
        let inner = match (self.cx.types.kind(ty), mutable) {
            (TyKind::SliceMut(elem), _) | (TyKind::Slice(elem), false) => {
                let elem = *elem;
                return Some((vec, elem));
            }
            (TyKind::RefMut(inner), _) => *inner,
            (TyKind::Ref(inner), false) => *inner,
            _ => {
                let want = if mutable { "&var Vec<..>" } else { "&Vec<..>" };
                self.error(format!("expected {want}"), arg.span);
                return None;
            }
        };
        let TyKind::Vec(elem) = *self.cx.types.kind(inner) else {
            self.error("expected reference to Vec", arg.span);
            return None;
        };
        let wrapped = self.mk(ExprKind::AddressOf(Place::Deref(Box::new(vec))), ty, span);
        Some((wrapped, elem))
    }
    fn slice_method(
        &mut self,
        name: &str,
        elem: Ty,
        receiver: Expr,
        args: &[Expression],
        expected: Option<Ty>,
        span: Span,
    ) -> Expr {
        let def = self.cx.prelude_def(&format!("__zeru_vec_{name}"));
        self.call_def(def, vec![elem], Some(receiver), args, expected, span)
    }
}

/// Parsed `{:spec}`: alignment/fill, zero-pad, width, decimal precision, and
/// integer radix `(base, uppercase)`.
#[derive(Debug, Clone, Copy, PartialEq, Default)]
struct Spec {
    fill: Option<u8>,
    align: Option<u8>,
    zero: bool,
    width: usize,
    precision: Option<usize>,
    radix: Option<(u64, bool)>,
}

const MAX_PRECISION: usize = 100;

const SPEC_FORM: &str =
    "A format spec is written as in {:>8}, {:<5}, {:*^7}, {:08.3}, {:.2}, {:x}, {:X}, {:o} or {:b}";

type Pieces = (Vec<Vec<u8>>, Vec<Option<Spec>>);

fn format_pieces(format: &[u8]) -> Result<Pieces, String> {
    let mut pieces = vec![Vec::new()];
    let mut specs = Vec::new();
    let mut bytes = format.iter().copied().peekable();
    while let Some(byte) = bytes.next() {
        match (byte, bytes.peek()) {
            (b'{', Some(b'}')) => {
                bytes.next();
                pieces.push(Vec::new());
                specs.push(None);
            }
            (b'{', Some(b':')) => {
                bytes.next();
                let mut text = Vec::new();
                loop {
                    match bytes.next() {
                        Some(b'}') => break,
                        Some(byte) => text.push(byte),
                        None => return Err(SPEC_FORM.to_string()),
                    }
                }
                specs.push(Some(parse_spec(&text)?));
                pieces.push(Vec::new());
            }
            (b'{', Some(b'{')) | (b'}', Some(b'}')) => {
                bytes.next();
                pieces.last_mut().unwrap().push(byte);
            }
            (b'{' | b'}', _) => {
                return Err("A brace in a format is '{}', '{:spec}', '{{' or '}}'".to_string());
            }
            _ => pieces.last_mut().unwrap().push(byte),
        }
    }
    Ok((pieces, specs))
}

fn parse_spec(text: &[u8]) -> Result<Spec, String> {
    let mut spec = Spec::default();
    let mut rest = text;
    let aligns = *b"<>^";
    match rest {
        [fill, align, ..] if aligns.contains(align) && fill.is_ascii() => {
            (spec.fill, spec.align) = (Some(*fill), Some(*align));
            rest = &rest[2..];
        }
        [align, ..] if aligns.contains(align) => {
            spec.align = Some(*align);
            rest = &rest[1..];
        }
        _ => {}
    }
    if let [b'0', more @ ..] = rest {
        spec.zero = true;
        rest = more;
    }
    let number = |rest: &mut &[u8]| -> Result<Option<usize>, String> {
        let digits = rest.iter().take_while(|b| b.is_ascii_digit()).count();
        let (written, after) = rest.split_at(digits);
        *rest = after;
        match written {
            [] => Ok(None),
            _ => std::str::from_utf8(written)
                .unwrap()
                .parse()
                .map(Some)
                .map_err(|_| SPEC_FORM.to_string()),
        }
    };
    spec.width = number(&mut rest)?.unwrap_or(0);
    if let [b'.', more @ ..] = rest {
        rest = more;
        spec.precision = Some(number(&mut rest)?.ok_or(SPEC_FORM)?);
    }
    if spec.precision.is_some_and(|p| p > MAX_PRECISION) {
        return Err(format!("A format writes at most {MAX_PRECISION} decimals"));
    }
    spec.radix = match rest {
        [] => None,
        [b'x'] => Some((16, false)),
        [b'X'] => Some((16, true)),
        [b'o'] => Some((8, false)),
        [b'b'] => Some((2, false)),
        _ => return Err(SPEC_FORM.to_string()),
    };
    Ok(spec)
}
const BIT_METHODS: &[(&str, BitOp)] = &[
    ("count_ones", BitOp::CountOnes),
    ("leading_zeros", BitOp::LeadingZeros),
    ("trailing_zeros", BitOp::TrailingZeros),
    ("rotate_left", BitOp::RotateLeft),
    ("rotate_right", BitOp::RotateRight),
    ("swap_bytes", BitOp::SwapBytes),
];

/// The bit method of an integer called `name`.
fn bit_op(name: &str) -> Option<BitOp> {
    BIT_METHODS
        .iter()
        .find(|(known, _)| *known == name)
        .map(|&(_, op)| op)
}

/// Whether reading `place` twice reads the same thing without evaluating
/// anything again: a local, or fields and constant elements of one.
fn stable(place: &Place) -> bool {
    match place {
        Place::Local(_) | Place::Capture(_) => true,
        Place::Field(base, _) => stable(base),
        Place::Index(base, index) => stable(base) && matches!(index.kind, ExprKind::Int(_)),
        Place::Deref(pointer) => matches!(&pointer.kind, ExprKind::Read(place) if stable(place)),
        Place::Temp(_) => false,
    }
}

/// `subject takes N argument(s), but M was/were given`.
pub(super) fn arity_message(subject: &str, wanted: usize, given: usize) -> String {
    let plural = if wanted == 1 { "" } else { "s" };
    let given = match given {
        1 => "1 was given".to_string(),
        count => format!("{count} were given"),
    };
    format!("{subject} takes {wanted} argument{plural}, but {given}")
}

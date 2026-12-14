//! Type checking. Each function instance is checked once, at its own types,
//! into the typed IR of [`crate::tir`]. A generic function or a method of a
//! generic struct becomes an instance only when something needs it, and an
//! instance is made once per set of type arguments.

mod body;
mod call;
mod closure;
mod consts;
mod eval;
mod expr;
mod infer;
mod interval;
mod pattern;
mod simd;
pub(crate) mod suggest;
mod types;

use std::cell::Cell;
use std::collections::{HashMap, HashSet, VecDeque};

use crate::ast::{Param, Statement, StatementKind, TypeParameter, TypeSpec};
use crate::errors::{Sources, Span, ZeruError, tidy};
use crate::items::{DefId, ItemKind, Items, ModuleId};
use crate::tir::{self, FnId};
use crate::token::Token;
use crate::ty::{Ty, TyKind, Types};

/// A function's signature with its type parameters still open: struct
/// parameters first, then its own.
#[derive(Clone)]
struct Sig {
    pub params: Vec<Ty>,
    pub ret: Ty,
    pub receiver: Receiver,
    pub generics: Vec<TypeParameter>,
    pub own_generics: usize,
    pub callables: Vec<Callable>,
}

/// A parameter written `fn(..)`: parameter `param` takes any closure that
/// takes `params` and returns `ret`, so its type is a type parameter of its
/// own, `generic`, after those written, and each closure an instance.
#[derive(Clone)]
struct Callable {
    pub param: usize,
    pub generic: usize,
    pub params: Vec<Ty>,
    pub ret: Ty,
}

/// A closure: its type, the function its body is, and the references it
/// holds to what it captured. One `named` is a function passed by name,
/// called with no references at all.
struct ClosureInfo {
    ty: Ty,
    body: FnId,
    fields: Vec<Ty>,
    named: bool,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Receiver {
    None,
    Shared,
    Mutable,
}

/// How many types a type argument may be made of, and how deeply nested,
/// before checking is taken to never end: a generic that asks for itself at
/// a larger type, as `f((x, x))` or `f(Box { v: x })` inside `f`, would go
/// on forever.
const MAX_TYPE_SIZE: usize = 1 << 16;
const MAX_TYPE_DEPTH: usize = 32;

struct StructDef {
    fields: Vec<(String, Ty)>,
}

/// A method a trait asks for: its name, whether it takes `self`, and the
/// types of its other parameters and of what it returns.
#[derive(Clone)]
struct TraitMethod {
    name: String,
    receiver: Receiver,
    params: Vec<Ty>,
    ret: Ty,
}

struct EnumDef {
    variants: Vec<(String, Vec<Ty>)>,
}

/// A global constant: checked once, at its own type, and copied where used.
enum ConstState {
    Checking,
    Done(tir::Expr),
}

/// A function instance: `def` at `args`, first asked for at `from` by the
/// body of `parent`.
struct Instance {
    def: Option<DefId>,
    args: Vec<Ty>,
    from: Span,
    parent: Option<FnId>,
}

/// Which `OutStream` write methods any checked `print`/`assert` needs.
#[derive(Default)]
struct PrintNeeds {
    bytes: bool,
    int: bool,
    uint: bool,
    float: bool,
}

pub struct Checker<'a> {
    items: &'a Items<'a>,
    sources: &'a Sources,
    pub types: Types,
    errors: Vec<ZeruError>,
    warnings: Vec<ZeruError>,
    used: HashSet<DefId>,

    sigs: HashMap<DefId, Option<Sig>>,
    structs: HashMap<DefId, StructDef>,
    enums: HashMap<DefId, EnumDef>,
    traits: HashMap<DefId, Vec<TraitMethod>>,
    consts: HashMap<DefId, ConstState>,

    instances: HashMap<(DefId, Vec<Ty>), FnId>,
    pending: VecDeque<FnId>,
    functions: Vec<Option<tir::Function>>,
    queued: Vec<Instance>,
    hooks: HashMap<(Ty, &'static str), FnId>,
    checking: Option<FnId>,
    closures: Vec<ClosureInfo>,
    broken: HashSet<FnId>,
    named_closures: HashMap<DefId, Ty>,
    unsatisfied: HashSet<(DefId, Vec<Ty>)>,
    adts_seen: HashSet<Ty>,
    unreported: Cell<Option<Span>>,
    prints: PrintNeeds,
    /// The bytes of a std.simd vector on the target being built for.
    simd_bytes: u64,
}

/// Where a type, a name or a call is being resolved: in which module, with
/// which type parameters in scope and what they stand for.
#[derive(Clone)]
struct Scope {
    module: ModuleId,
    generics: Vec<String>,
    args: Vec<Ty>,
}

impl<'a> Checker<'a> {
    pub fn new(items: &'a Items<'a>, sources: &'a Sources, simd_bytes: u64) -> Self {
        Self {
            items,
            sources,
            types: Types::new(),
            errors: items.errors.clone(),
            warnings: Vec::new(),
            used: HashSet::new(),
            sigs: HashMap::new(),
            structs: HashMap::new(),
            enums: HashMap::new(),
            traits: HashMap::new(),
            consts: HashMap::new(),
            instances: HashMap::new(),
            pending: VecDeque::new(),
            functions: Vec::new(),
            queued: Vec::new(),
            hooks: HashMap::new(),
            checking: None,
            closures: Vec::new(),
            broken: HashSet::new(),
            named_closures: HashMap::new(),
            unsatisfied: HashSet::new(),
            adts_seen: HashSet::new(),
            unreported: Cell::new(None),
            prints: PrintNeeds::default(),
            simd_bytes,
        }
    }

    fn note_print(&mut self, newline: bool, pieces: &[Vec<u8>], values: &[tir::Expr]) {
        if newline || pieces.iter().any(|p| !p.is_empty()) {
            self.prints.bytes = true;
        }
        for value in values {
            match self.types.kind(value.ty) {
                TyKind::Int(int) if int.signed() => self.prints.int = true,
                TyKind::Int(_) => self.prints.uint = true,
                TyKind::F32 | TyKind::F64 => self.prints.float = true,
                _ => self.prints.bytes = true,
            }
        }
    }

    fn error(&mut self, message: impl Into<String>, span: Span) -> &mut ZeruError {
        self.errors.push(ZeruError::semantic(message, span));
        self.errors.last_mut().expect("pushed above")
    }

    fn warn(&mut self, message: impl Into<String>, span: Span) -> &mut ZeruError {
        self.warnings.push(ZeruError::warning(message, span));
        self.warnings.last_mut().expect("pushed above")
    }

    /// Note that `def` is named at `at`, unless `at` is its own declaration.
    fn note_use(&mut self, def: DefId, at: Span) {
        if at != self.items.item(def).decl.span {
            self.used.insert(def);
        }
    }

    /// Warn about each private function and constant nothing names. A name
    /// that starts with `_` is left alone, and so is one written in a
    /// generic function never checked, since no call made an instance of it.
    fn warn_unused_items(&mut self) {
        let unchecked: Vec<Span> = (0..self.items.items.len() as u32)
            .map(DefId)
            .filter(|&def| {
                !self.generics_of_fn(def).is_empty()
                    && !self.items.is_std(def)
                    && !self.instances.keys().any(|(instance, _)| *instance == def)
            })
            .map(|def| {
                let decl = self.items.item(def).decl;
                match &decl.kind {
                    StatementKind::Function { body, .. } => body
                        .last()
                        .map_or(decl.span, |last| decl.span.merge(last.span)),
                    _ => decl.span,
                }
            })
            .collect();
        for (at, item) in self.items.items.iter().enumerate() {
            let def = DefId(at as u32);
            let (StatementKind::Function { name, .. } | StatementKind::Var { name, .. }) =
                &item.decl.kind
            else {
                continue;
            };
            if item.is_pub
                || self.used.contains(&def)
                || self.items.is_std(def)
                || self.is_main(def)
                || name.starts_with(['_', '#', '!'])
                || item.owner.is_some() && name == "drop"
                || unchecked.iter().any(|&body| {
                    body.start != item.decl.span.start && self.sources.word_in(body, name).is_some()
                })
            {
                continue;
            }
            let what = match item.kind {
                ItemKind::Fn => "Function",
                _ => "Constant",
            };
            let head = self.sources.first_line(item.decl.span);
            let named = self.sources.word_in(head, name);
            let warning = self.warn(
                format!("{what} '{name}' is never used"),
                named.unwrap_or(head),
            );
            warning.help(format!("remove it, or name it '_{name}' to keep it unused"));
            if let Some(at) = named {
                warning.fix(Span::new(at.start, at.start), "_");
            }
        }
        for &(module, statement) in &self.items.imports {
            let StatementKind::Import { path, symbols } = &statement.kind else {
                continue;
            };
            let used = |name: &str| {
                self.items.import_used(module, name)
                    || unchecked
                        .iter()
                        .any(|&body| self.sources.word_in(body, name).is_some())
            };
            let symbols = symbols.as_deref().unwrap_or_default();
            let unused: Vec<&String> = symbols.iter().filter(|s| !used(s)).collect();
            if unused.len() == symbols.len() && !used(path.last().map_or("", |s| s)) {
                self.warn(
                    format!("Import '{}' is never used", path.join(".")),
                    statement.span,
                )
                .help("remove it")
                .fix(statement.span, "");
                continue;
            }
            for symbol in unused {
                let at = self.sources.word_in(statement.span, symbol);
                self.warn(
                    format!("'{symbol}' is imported but never used"),
                    at.unwrap_or(statement.span),
                )
                .help("remove it from the list");
            }
        }
    }

    /// Check everything reachable and return the program, or the errors.
    pub fn check(self) -> Result<tir::Program, Vec<ZeruError>> {
        self.check_items(false)
    }

    #[cfg(test)]
    pub(crate) fn check_all_std(self) -> Result<tir::Program, Vec<ZeruError>> {
        self.check_items(true)
    }

    fn check_items(mut self, include_std: bool) -> Result<tir::Program, Vec<ZeruError>> {
        for (at, item) in self.items.items.iter().enumerate() {
            if matches!(item.kind, ItemKind::Struct | ItemKind::Enum) {
                self.types.name_adt(DefId(at as u32), item.name.clone());
            }
        }
        let defs: Vec<DefId> = (0..self.items.items.len() as u32)
            .map(DefId)
            .filter(|&def| include_std || !self.items.is_std(def))
            .collect();
        for &def in &defs {
            let item = self.items.item(def);
            match item.kind {
                ItemKind::Struct => _ = self.struct_def(def),
                ItemKind::Enum => _ = self.enum_def(def),
                ItemKind::Trait => _ = self.trait_def(def),
                ItemKind::Const => _ = self.const_value(def, item.decl.span),
                ItemKind::Fn => _ = self.sig(def),
            }
        }
        let mut tests = Vec::new();
        for &def in &defs {
            let item = self.items.item(def);
            if item.kind != ItemKind::Fn
                || !self
                    .sig(def)
                    .is_some_and(|sig| sig.generics.is_empty() && sig.callables.is_empty())
            {
                continue;
            }
            let id = self.instance(def, Vec::new(), item.decl.span);
            if matches!(&item.decl.kind, StatementKind::Function { name, .. } if name.starts_with('#'))
            {
                tests.push(id);
            }
        }
        self.check_recursive_types(&defs);
        self.drain();
        let (mut structs, mut enums, mut done) = (HashMap::new(), HashMap::new(), 0);
        self.layouts_into(&mut structs, &mut enums, &mut done);
        let runtime = self.runtime(!tests.is_empty());
        self.layouts_into(&mut structs, &mut enums, &mut done);
        for closure in &self.closures {
            let fields = closure.fields.clone();
            structs.insert(
                closure.ty,
                tir::StructLayout {
                    fields,
                    drop: None,
                    copy: None,
                },
            );
        }
        self.warn_unused_items();
        let owning = self
            .types
            .all()
            .filter(|&ty| self.types.is_concrete(ty) && self.owns_heap(ty))
            .collect();

        let mut errors = self.errors;
        if let (true, Some(span)) = (errors.is_empty(), self.unreported.get()) {
            errors.push(ZeruError::semantic(
                "Internal compiler error: this expression failed to check without saying why; please report it",
                span,
            ));
        }
        if !errors.is_empty() {
            tidy(&mut errors);
            return Err(errors);
        }
        Ok(tir::Program {
            types: self.types,
            functions: self.functions.into_iter().map(Option::unwrap).collect(),
            structs,
            enums,
            owning,
            hooks: self.hooks,
            runtime: runtime.expect("the prelude declares the runtime"),
            tests,
            warnings: self.warnings,
        })
    }

    /// The layout of every struct and enum type the program names, with the
    /// `drop` method of each struct that has one. Making those methods can
    /// name more types, so this repeats until nothing new turns up.
    fn layouts_into(
        &mut self,
        structs: &mut HashMap<Ty, tir::StructLayout>,
        enums: &mut HashMap<Ty, tir::EnumLayout>,
        done: &mut usize,
    ) {
        while *done < self.types.len() {
            let upto = self.types.len();
            for ty in self
                .types
                .all()
                .skip(*done)
                .take(upto - *done)
                .collect::<Vec<_>>()
            {
                let TyKind::Adt(def, args) = self.types.kind(ty).clone() else {
                    continue;
                };
                if !self.types.is_concrete(ty) || self.unsatisfied.contains(&(def, args.clone())) {
                    continue;
                }
                if self.items.item(def).kind == ItemKind::Enum {
                    let variants = self.variants_of(def).into_iter().map(|(_, f)| f).collect();
                    enums.insert(ty, tir::EnumLayout { variants });
                    continue;
                }
                let fields = self.fields_of(ty).into_iter().map(|(_, f)| f).collect();
                let drop = self
                    .items
                    .method(def, "drop")
                    .map(|method| self.instance(method, args.clone(), Span::default()));
                let copy = (self.items.is_std(def) && !self.runs_drop(ty))
                    .then(|| self.items.method(def, "__copy"))
                    .flatten()
                    .map(|method| self.instance(method, args, Span::default()));
                structs.insert(ty, tir::StructLayout { fields, drop, copy });
            }
            *done = upto;
            self.drain();
        }
    }

    /// Keep the body of closure `ty`, checked already, as a function of its
    /// own.
    fn add_closure(&mut self, ty: Ty, body: tir::Function, fields: Vec<Ty>, named: bool) -> FnId {
        let id = FnId(self.functions.len() as u32);
        self.queued.push(Instance {
            def: None,
            args: Vec::new(),
            from: body.span,
            parent: None,
        });
        self.functions.push(Some(body));
        self.closures.push(ClosureInfo {
            ty,
            body: id,
            fields,
            named,
        });
        id
    }

    /// The function closure `ty` runs, and whether it is called with no
    /// references, as a function passed by name is.
    fn closure_body(&self, ty: Ty) -> (FnId, bool) {
        let closure = self
            .closures
            .iter()
            .find(|closure| closure.ty == ty)
            .expect("each closure is kept as it is made");
        (closure.body, closure.named)
    }

    fn drain(&mut self) {
        while let Some(id) = self.pending.pop_front() {
            self.check_instance(id);
        }
    }

    /// Check function instance `id`, unless it is checked already.
    fn check_instance(&mut self, id: FnId) {
        if self.functions[id.0 as usize].is_some() {
            return;
        }
        let instance = &self.queued[id.0 as usize];
        let (def, args) = (
            instance.def.expect("a queued function has a def"),
            instance.args.clone(),
        );
        let errors = self.errors.len();
        let outer = self.checking.replace(id);
        let function = body::check_function(self, def, &args);
        self.checking = outer;
        if self.errors.len() > errors {
            self.broken.insert(id);
        }
        self.functions[id.0 as usize] = Some(function);
    }

    /// Whether the instance being checked was asked for, at some remove, by
    /// an instance of `def`: a call to `def` from it is recursion.
    fn recursive(&self, def: DefId) -> bool {
        std::iter::successors(self.checking, |id| self.queued[id.0 as usize].parent)
            .any(|id| self.queued[id.0 as usize].def == Some(def))
    }

    /// The function instance `def` at `args`, made and queued the first time.
    fn instance(&mut self, def: DefId, args: Vec<Ty>, from: Span) -> FnId {
        self.note_use(def, from);
        if let Some(&id) = self.instances.get(&(def, args.clone())) {
            return id;
        }
        let id = FnId(self.functions.len() as u32);
        self.functions.push(None);
        self.queued.push(Instance {
            def: Some(def),
            args: args.clone(),
            from,
            parent: self.checking,
        });
        self.instances.insert((def, args), id);
        self.pending.push_back(id);
        id
    }

    fn scope_of(&self, def: DefId, args: &[Ty]) -> Scope {
        let item = self.items.item(def);
        let generics = match item.kind {
            ItemKind::Fn => self.generics_of_fn(def),
            ItemKind::Struct => generics_of(item.decl).to_vec(),
            _ => Vec::new(),
        };
        Scope {
            module: item.module,
            generics: generics.into_iter().map(|g| g.name).collect(),
            args: args.to_vec(),
        }
    }

    fn generics_of_fn(&self, def: DefId) -> Vec<TypeParameter> {
        let item = self.items.item(def);
        let mut generics = item
            .owner
            .map(|owner| generics_of(self.items.item(owner).decl).to_vec())
            .unwrap_or_default();
        generics.extend(generics_of(item.decl).iter().cloned());
        generics
    }

    fn sig(&mut self, def: DefId) -> Option<Sig> {
        if let Some(sig) = self.sigs.get(&def) {
            return sig.clone();
        }
        self.sigs.insert(def, None);
        let sig = self.resolve_sig(def);
        self.sigs.insert(def, sig.clone());
        sig
    }

    fn resolve_sig(&mut self, def: DefId) -> Option<Sig> {
        let item = self.items.item(def);
        let StatementKind::Function {
            name,
            params,
            return_type,
            type_params,
            ..
        } = &item.decl.kind
        else {
            return None;
        };
        let span = item.decl.span;
        let full = item.name.clone();
        let generics = self.generics_of_fn(def);
        let scope = self.scope_of(def, &[]);

        if let Some(owner) = item.owner {
            let shadowed = type_params.iter().find(|own| {
                generics_of(self.items.item(owner).decl)
                    .iter()
                    .any(|p| p.name == own.name)
            });
            if let Some(param) = shadowed {
                let owner_name = self.items.item(owner).name.clone();
                self.error(
                    format!(
                        "Type parameter '{}' of '{name}' is already a parameter of {owner_name}",
                        param.name
                    ),
                    span,
                );
                return None;
            }
        }
        if let Some(dup) = first_duplicate(params.iter().map(|p| &p.name)) {
            self.error(
                format!("Function '{full}' declares parameter '{dup}' twice"),
                span,
            );
        }
        if let Some(dup) = first_duplicate(type_params.iter().map(|p| &p.name)) {
            self.error(
                format!("Function '{full}' declares type parameter '{dup}' twice"),
                span,
            );
            return None;
        }
        self.check_bound_names(type_params, item.module, span);

        let mut receiver = Receiver::None;
        let mut param_tys = Vec::new();
        let mut callables = Vec::new();
        for (index, param) in params.iter().enumerate() {
            if let TypeSpec::Fn(takes, returns) = &param.ty {
                let generic = generics.len() + callables.len();
                let takes = takes
                    .iter()
                    .map(|ty| self.resolve_type(ty, &scope, span))
                    .collect();
                let ret = self.resolve_return(returns.as_deref(), &scope, span);
                callables.push(Callable {
                    param: index,
                    generic,
                    params: takes,
                    ret,
                });
                param_tys.push(self.types.intern(TyKind::Param(generic as u32)));
                continue;
            }
            if param.name == "self" {
                match item.owner {
                    Some(owner) if index == 0 => {
                        receiver = if param.mutable {
                            Receiver::Mutable
                        } else {
                            Receiver::Shared
                        };
                        let args: Vec<Ty> = (0..generics_of(self.items.item(owner).decl).len())
                            .map(|at| self.types.intern(TyKind::Param(at as u32)))
                            .collect();
                        param_tys.push(self.types.intern(TyKind::Adt(owner, args)));
                    }
                    _ => {
                        self.error("'self' parameter allowed only in struct methods", span);
                        param_tys.push(Types::ERROR);
                    }
                }
                continue;
            }
            param_tys.push(self.resolve_type(&param.ty, &scope, span));
        }
        let ret = self.resolve_return(return_type.as_ref(), &scope, span);

        if self.is_main(def) {
            if !params.is_empty() {
                self.error("Function 'main' must not take arguments", span);
            }
            if !type_params.is_empty() {
                self.error("Function 'main' must not take type parameters", span);
            }
            if ret != Types::VOID {
                let shown = crate::errors::with_article(&self.types.show(ret));
                self.error(
                    format!("Function 'main' returns nothing, so it cannot return {shown}"),
                    self.sources.first_line(span),
                )
                .help("end the program with a status code by calling exit(code)");
            }
        }
        if item.owner.is_some() && name == "drop" {
            if !type_params.is_empty() {
                self.error("A 'drop' method must not take type parameters", span);
            }
            if params.len() != 1 || receiver != Receiver::Mutable || return_type.is_some() {
                self.error(
                    "A 'drop' method takes only 'var self' and returns nothing",
                    span,
                );
            }
        }
        if item.owner.is_some() && name == "copy" {
            self.error(
                "'copy' is the built-in deep copy; give this method another name",
                span,
            );
        }

        Some(Sig {
            params: param_tys,
            ret,
            receiver,
            own_generics: type_params.len(),
            generics,
            callables,
        })
    }

    fn struct_def(&mut self, def: DefId) -> &StructDef {
        if !self.structs.contains_key(&def) {
            let item = self.items.item(def);
            let StatementKind::Struct {
                fields,
                type_params,
                ..
            } = &item.decl.kind
            else {
                unreachable!("a struct item is a struct")
            };
            self.structs.insert(def, StructDef { fields: Vec::new() });
            self.types.name_adt(def, item.name.clone());
            if let Some(dup) = first_duplicate(fields.iter().map(|(f, _)| f)) {
                let message = format!("Struct '{}' declares field '{dup}' twice", item.name);
                self.error(message, item.decl.span);
            }
            if let Some(dup) = first_duplicate(type_params.iter().map(|p| &p.name)) {
                let message = format!(
                    "Struct '{}' declares type parameter '{dup}' twice",
                    item.name
                );
                self.error(message, item.decl.span);
            }
            self.check_bound_names(type_params, item.module, item.decl.span);
            let scope = self.scope_of(def, &[]);
            let resolved = fields
                .iter()
                .map(|(name, spec)| {
                    (
                        name.clone(),
                        self.resolve_type(spec, &scope, item.decl.span),
                    )
                })
                .collect();
            self.structs.get_mut(&def).unwrap().fields = resolved;
        }
        &self.structs[&def]
    }

    fn enum_def(&mut self, def: DefId) -> &EnumDef {
        if !self.enums.contains_key(&def) {
            let item = self.items.item(def);
            let StatementKind::Enum { variants, .. } = &item.decl.kind else {
                unreachable!("an enum item is an enum")
            };
            self.types.name_adt(def, item.name.clone());
            self.enums.insert(
                def,
                EnumDef {
                    variants: Vec::new(),
                },
            );
            if let Some(dup) = first_duplicate(variants.iter().map(|(v, _)| v)) {
                let message = format!("Enum '{}' declares variant '{dup}' twice", item.name);
                self.error(message, item.decl.span);
            }
            let scope = self.scope_of(def, &[]);
            let resolved = variants
                .iter()
                .map(|(name, fields)| {
                    let fields = fields
                        .iter()
                        .map(|spec| self.resolve_type(spec, &scope, item.decl.span))
                        .collect();
                    (name.clone(), fields)
                })
                .collect();
            self.enums.get_mut(&def).unwrap().variants = resolved;
        }
        &self.enums[&def]
    }

    fn trait_def(&mut self, def: DefId) -> Vec<TraitMethod> {
        if let Some(methods) = self.traits.get(&def) {
            return methods.clone();
        }
        let item = self.items.item(def);
        let StatementKind::Trait { methods, .. } = &item.decl.kind else {
            unreachable!("a trait item is a trait")
        };
        let scope = self.scope_of(def, &[]);
        let span = item.decl.span;
        if let Some(dup) = first_duplicate(methods.iter().map(|m| &m.name)) {
            let message = format!("Trait '{}' declares method '{dup}' twice", item.name);
            self.error(message, span);
        }
        let mut shape = Vec::new();
        for method in methods {
            let is_self = |spec: &TypeSpec| matches!(spec, TypeSpec::Named(name) if name == "self");
            if method.params.iter().skip(1).any(|p| is_self(&p.ty)) {
                self.error("'self' must be the first parameter of a method", span);
            }
            let receiver = match method.params.first() {
                Some(p) if is_self(&p.ty) && p.mutable => Receiver::Mutable,
                Some(p) if is_self(&p.ty) => Receiver::Shared,
                _ => Receiver::None,
            };
            let params = method
                .params
                .iter()
                .filter(|p| !is_self(&p.ty))
                .map(|p| self.resolve_type(&p.ty, &scope, span))
                .collect();
            let ret = self.resolve_return(method.return_type.as_ref(), &scope, span);
            shape.push(TraitMethod {
                name: method.name.clone(),
                receiver,
                params,
                ret,
            });
        }
        self.traits.insert(def, shape.clone());
        shape
    }

    /// Report a bound that names no trait, where the type parameter is
    /// declared.
    fn check_bound_names(&mut self, generics: &[TypeParameter], module: ModuleId, span: Span) {
        for bound in generics.iter().filter_map(|param| param.bound.as_ref()) {
            if matches!(bound.as_str(), "Eq" | "Ord" | "Num" | "Hash")
                || matches!(bound.as_str(), "Int" | "Float") && self.sources.in_std(span)
            {
                continue;
            }
            match self.items.lookup_trait(module, bound) {
                Some(def) if bound.contains("::") => self.check_visible(def, module, span),
                Some(_) => {}
                None => {
                    let mut known = self.items.names_of(module, ItemKind::Trait, false);
                    known.extend(["Eq", "Ord", "Num", "Hash"].map(String::from));
                    let at = self.sources.word_in(span, bound);
                    let error = self.error(
                        format!("Unknown trait '{bound}' in a bound"),
                        at.unwrap_or(span),
                    );
                    suggest::did_you_mean(error, bound, &known, at);
                }
            }
        }
    }

    /// The parts a tuple or struct compares and hashes by, in order.
    fn parts_of(&mut self, ty: Ty) -> Option<Vec<Ty>> {
        match self.types.kind(ty).clone() {
            TyKind::Tuple(parts) => Some(parts),
            _ if self.is_struct(ty).is_some() => {
                Some(self.fields_of(ty).into_iter().map(|(_, ty)| ty).collect())
            }
            _ => None,
        }
    }

    /// Whether `ty` is a float, or a compound type holding one.
    fn has_float(&mut self, ty: Ty) -> bool {
        if let Some(parts) = self.parts_of(ty) {
            return parts.into_iter().any(|part| self.has_float(part));
        }
        match *self.types.kind(ty) {
            TyKind::Array(elem, _) | TyKind::Vec(elem) => self.has_float(elem),
            _ => self.types.is_float(ty),
        }
    }

    /// The fields of a struct at the given type arguments.
    fn fields_of(&mut self, ty: Ty) -> Vec<(String, Ty)> {
        let TyKind::Adt(def, args) = self.types.kind(ty).clone() else {
            return Vec::new();
        };
        if self.items.item(def).kind != ItemKind::Struct {
            return Vec::new();
        }
        let fields = self.struct_def(def).fields.clone();
        fields
            .into_iter()
            .map(|(name, field)| (name, self.types.subst(field, &args)))
            .collect()
    }

    fn variants_of(&mut self, def: DefId) -> Vec<(String, Vec<Ty>)> {
        self.enum_def(def).variants.clone()
    }

    fn is_enum(&self, ty: Ty) -> Option<DefId> {
        match self.types.kind(ty) {
            TyKind::Adt(def, _) if self.items.item(*def).kind == ItemKind::Enum => Some(*def),
            _ => None,
        }
    }

    fn is_struct(&self, ty: Ty) -> Option<DefId> {
        match self.types.kind(ty) {
            TyKind::Adt(def, _) if self.items.item(*def).kind == ItemKind::Struct => Some(*def),
            _ => None,
        }
    }

    fn enum_has_data(&mut self, def: DefId) -> bool {
        self.enum_def(def)
            .variants
            .iter()
            .any(|(_, f)| !f.is_empty())
    }

    /// Whether a value of `ty` owns memory or has a `drop`: what is freed
    /// when it goes, copied deeply by `.copy()`, and moved rather than copied.
    fn owns_heap(&mut self, ty: Ty) -> bool {
        self.owns_past(ty, true, &mut Vec::new())
    }

    /// Whether a value of `ty` has a `drop` or holds one that does, which
    /// both copies of a `.copy()` would run.
    fn runs_drop(&mut self, ty: Ty) -> bool {
        self.owns_past(ty, false, &mut Vec::new())
    }

    /// Whether `ty` has a `drop`, or with `vec`, owns memory, in itself or
    /// in what it holds.
    fn owns_past(&mut self, ty: Ty, vec: bool, seen: &mut Vec<Ty>) -> bool {
        match self.types.kind(ty).clone() {
            TyKind::Vec(inner) => vec || self.owns_past(inner, vec, seen),
            TyKind::Adt(def, _) if !seen.contains(&ty) => {
                seen.push(ty);
                match self.items.item(def).kind {
                    ItemKind::Struct => {
                        // A std struct with `__copy` manages its own slots,
                        // its `drop` only drops elements, and its fields expose them.
                        let has_copy =
                            self.items.is_std(def) && self.items.method(def, "__copy").is_some();
                        let own_drop =
                            (!has_copy || vec) && self.items.method(def, "drop").is_some();
                        own_drop
                            || self
                                .fields_of(ty)
                                .into_iter()
                                .any(|(_, field)| self.owns_past(field, vec, seen))
                    }
                    _ => self
                        .variants_of(def)
                        .into_iter()
                        .flat_map(|(_, fields)| fields)
                        .any(|field| self.owns_past(field, vec, seen)),
                }
            }
            TyKind::Tuple(parts) => parts
                .into_iter()
                .any(|part| self.owns_past(part, vec, seen)),
            TyKind::Array(inner, _) | TyKind::Optional(inner) | TyKind::Result(inner) => {
                self.owns_past(inner, vec, seen)
            }
            _ => false,
        }
    }

    /// Note that values of `ty` exist, so its layout is needed, and for a
    /// generic struct its `drop`.
    fn note_adt(&mut self, ty: Ty, span: Span) {
        if !self.types.is_concrete(ty) || !self.adts_seen.insert(ty) {
            return;
        }
        let TyKind::Adt(def, args) = self.types.kind(ty).clone() else {
            return;
        };
        if self.types.too_big(ty, MAX_TYPE_SIZE, MAX_TYPE_DEPTH) {
            let base = self.items.item(def).name.clone();
            self.error(
                format!("Checking the methods of '{base}' asks for ever deeper instances of it, without end"),
                span,
            );
            return;
        }
        let generics = generics_of(self.items.item(def).decl).to_vec();
        if !self.check_bounds(def, &generics, &args, span) {
            return;
        }
        for field in self.fields_of(ty).into_iter().map(|(_, ty)| ty) {
            self.note_types_in(field, span);
        }
        if self.items.item(def).kind == ItemKind::Enum {
            for field in self.variants_of(def).into_iter().flat_map(|(_, f)| f) {
                self.note_types_in(field, span);
            }
            return;
        }
        if !args.is_empty() {
            if let Some(drop) = self.items.method(def, "drop") {
                self.instance(drop, args.clone(), span);
            }
            if self.items.is_std(def)
                && !self.runs_drop(ty)
                && let Some(copy) = self.items.method(def, "__copy")
            {
                self.instance(copy, args, span);
            }
        }
    }

    fn note_types_in(&mut self, ty: Ty, span: Span) {
        if matches!(self.types.kind(ty), TyKind::Adt(..)) {
            return self.note_adt(ty, span);
        }
        for arg in self.types.args(ty).unwrap_or_default() {
            self.note_types_in(arg, span);
        }
    }

    /// Whether `ty` can be a hash map key: an integer, a bool, text, a plain
    /// enum, or a tuple, struct, array or Vec of those.
    fn hashes(&mut self, ty: Ty) -> bool {
        if let Some(applies) = self.hook(ty, "__hash", &mut |this, arg| this.hashes(arg)) {
            return applies;
        }
        if let Some(parts) = self.parts_of(ty) {
            return parts.into_iter().all(|part| self.hashes(part));
        }
        match *self.types.kind(ty) {
            TyKind::Array(elem, _) | TyKind::Vec(elem) => self.hashes(elem),
            _ => {
                self.types.as_int(ty).is_some()
                    || ty == Types::BOOL
                    || ty == Types::STR
                    || ty == Types::STRING
                    || self.is_enum(ty).is_some_and(|def| !self.enum_has_data(def))
            }
        }
    }

    /// For a std type with `__eq`, which compares and hashes only through
    /// `__eq`, `__cmp` and `__hash`: whether it has `hook` and its type
    /// arguments all `meet` the same need, keeping the hook for MIR. None for
    /// a type compared field by field.
    pub(super) fn hook(
        &mut self,
        ty: Ty,
        hook: &'static str,
        meet: &mut dyn FnMut(&mut Self, Ty) -> bool,
    ) -> Option<bool> {
        let TyKind::Adt(def, args) = self.types.kind(ty).clone() else {
            return None;
        };
        if !self.items.is_std(def) || self.items.method(def, "__eq").is_none() {
            return None;
        }
        let Some(method) = self.items.method(def, hook) else {
            return Some(false);
        };
        if !args.iter().all(|&arg| meet(self, arg)) {
            return Some(false);
        }
        if !self.hooks.contains_key(&(ty, hook)) {
            let id = self.instance(method, args, Span::default());
            self.hooks.insert((ty, hook), id);
        }
        Some(true)
    }

    /// Report an argument that does not meet its parameter's bound, once per
    /// item and arguments, so the complaint lands on the use, not inside.
    fn check_bounds(
        &mut self,
        def: DefId,
        generics: &[TypeParameter],
        args: &[Ty],
        span: Span,
    ) -> bool {
        if self.unsatisfied.contains(&(def, args.to_vec())) {
            return false;
        }
        let module = self.items.item(def).module;
        let mut satisfied = true;
        for (param, &arg) in generics.iter().zip(args) {
            let Some(bound) = &param.bound else {
                continue;
            };
            if self.types.contains_param(arg) || self.types.is_error(arg) {
                continue;
            }
            let ok = match bound.as_str() {
                "Eq" => self.operator_applies(&Token::Eq, arg),
                "Ord" => self.operator_applies(&Token::Lt, arg),
                "Num" => self.operator_applies(&Token::Plus, arg),
                "Int" => self.types.as_int(arg).is_some(),
                "Float" => self.types.is_float(arg),
                "Hash" => self.hashes(arg),
                _ => match self.items.lookup_trait(module, bound) {
                    Some(trait_def) => self.has_trait_methods(arg, trait_def, module),
                    None => continue,
                },
            };
            if !ok {
                let (base, shown) = (self.items.shown(def), self.types.show(arg));
                let message = match bound.as_str() {
                    "Int" => format!("'{base}' takes integers, not {shown}"),
                    "Float" => format!("'{base}' takes floats, not {shown}"),
                    _ => format!(
                        "'{base}' asks for {}: {bound}, which {shown} does not satisfy",
                        param.name
                    ),
                };
                self.error(message, span);
                if let Some(trait_def) = self.items.lookup_trait(module, bound) {
                    self.explain_unmet(arg, trait_def, bound, module);
                }
                satisfied = false;
            }
        }
        if !satisfied {
            self.unsatisfied.insert((def, args.to_vec()));
        }
        satisfied
    }

    /// A type meets a trait by having its methods, with the same parameter
    /// and return types, visible to the generic in `from` that asks for it;
    /// there is no other way to say that it does.
    fn has_trait_methods(&mut self, ty: Ty, trait_def: DefId, from: ModuleId) -> bool {
        self.is_struct(ty).is_some() && self.unmet_method(ty, trait_def, from).is_none()
    }

    /// The first method of `trait_def` the struct `ty` lacks, has with other
    /// parameter or return types, or keeps private from `from`, with the one
    /// it has by that name and how it reads.
    fn unmet_method(
        &mut self,
        ty: Ty,
        trait_def: DefId,
        from: ModuleId,
    ) -> Option<(TraitMethod, Option<(DefId, String)>)> {
        let owner = self.is_struct(ty)?;
        let TyKind::Adt(_, args) = self.types.kind(ty).clone() else {
            return None;
        };
        self.trait_def(trait_def).into_iter().find_map(|wanted| {
            let Some((method, sig)) = self
                .items
                .method(owner, &wanted.name)
                .and_then(|m| Some((m, self.sig(m)?)))
            else {
                return Some((wanted, None));
            };
            let takes_self = sig.receiver != Receiver::None;
            let params = self
                .types
                .subst_all(&sig.params[usize::from(takes_self)..], &args);
            let ret = self.types.subst(sig.ret, &args);
            let same =
                |have: Ty, want: Ty| have == want || have == Types::ERROR || want == Types::ERROR;
            let receiver_ok = sig.receiver == wanted.receiver
                || (wanted.receiver == Receiver::Mutable && sig.receiver == Receiver::Shared);
            if receiver_ok
                && sig.own_generics == 0
                && sig.callables.is_empty()
                && params.len() == wanted.params.len()
                && params.iter().zip(&wanted.params).all(|(&p, &w)| same(p, w))
                && same(ret, wanted.ret)
                && self.items.visible(method, from)
            {
                return None;
            }
            let shown = self.signature(&wanted.name, sig.receiver, &params, ret);
            Some((wanted, Some((method, shown))))
        })
    }

    /// `fn name(self, ..) ret` as a method with these types is written.
    fn signature(&self, name: &str, receiver: Receiver, params: &[Ty], ret: Ty) -> String {
        let receiver = match receiver {
            Receiver::None => None,
            Receiver::Shared => Some("self".to_string()),
            Receiver::Mutable => Some("var self".to_string()),
        };
        let params: Vec<String> = receiver
            .into_iter()
            .chain(params.iter().map(|&p| self.types.show(p)))
            .collect();
        let ret = match ret == Types::VOID {
            true => String::new(),
            false => format!(" {}", self.types.show(ret)),
        };
        format!("fn {name}({}){ret}", params.join(", "))
    }

    /// Say in the last error why `ty` does not meet `trait_def`, named
    /// `bound`, for a generic in `from`: the method it lacks, has with other
    /// types, or keeps private.
    fn explain_unmet(&mut self, ty: Ty, trait_def: DefId, bound: &str, from: ModuleId) {
        let shown = self.types.show(ty);
        let Some(owner) = self.is_struct(ty) else {
            let error = self.errors.last_mut().expect("reported above");
            error.help(format!("only a struct can meet a trait, not {shown}"));
            return;
        };
        let Some((wanted, found)) = self.unmet_method(ty, trait_def, from) else {
            return;
        };
        let asked = self.signature(&wanted.name, wanted.receiver, &wanted.params, wanted.ret);
        let items = self.items;
        let names: Vec<String> = items
            .methods_of(owner)
            .filter_map(|m| items.item(m).name.rsplit("::").next().map(String::from))
            .collect();
        let head = |method: DefId| self.sources.first_line(items.item(method).decl.span);
        let private = found
            .as_ref()
            .map(|(method, _)| *method)
            .filter(|&method| !items.visible(method, from));
        let fix = private.filter(|&method| !items.is_std(method)).map(head);
        let note = match &found {
            Some((method, has)) => {
                let without = if private.is_some() {
                    ", without pub"
                } else {
                    ""
                };
                Some((format!("{shown} has {has} here{without}"), head(*method)))
            }
            None => suggest::closest(&wanted.name, &names).and_then(|near| {
                let method = items.method(owner, near)?;
                let text = format!("{shown} has '{near}' here, not '{}'", wanted.name);
                Some((text, head(method)))
            }),
        };
        let error = self.errors.last_mut().expect("reported above");
        match found {
            Some(_) if private.is_some() => {
                error.help("only a pub method meets a bound outside its own module")
            }
            Some(_) => error.help(format!("{bound} asks for {asked}")),
            None => error.help(format!(
                "{shown} has no method '{}', and {bound} asks for {asked}",
                wanted.name
            )),
        };
        if let Some(decl) = fix {
            error.fix(Span::new(decl.start, decl.start), "pub ");
        }
        if let Some((text, span)) = note {
            error.note(text, span);
        }
    }

    fn check_visible(&mut self, def: DefId, from: ModuleId, span: Span) {
        if !self.items.visible(def, from) {
            self.errors.push(self.items.private_error(def, span));
        }
    }

    /// A struct or enum that stores itself, directly or through another, has
    /// no finite size.
    fn check_recursive_types(&mut self, defs: &[DefId]) {
        for &def in defs {
            let item = self.items.item(def);
            if !matches!(item.kind, ItemKind::Struct | ItemKind::Enum) {
                continue;
            }
            if self.stores_by_value(def, def, &mut HashSet::new()) {
                let message = format!("'{}' stores itself, so it has no finite size", item.name);
                let head = self.sources.first_line(item.decl.span);
                self.error(message, head)
                    .help("keep the inner one in a Vec, which holds it apart on the heap");
            }
        }
    }

    fn stores_by_value(&mut self, from: DefId, target: DefId, seen: &mut HashSet<DefId>) -> bool {
        let fields: Vec<Ty> = match self.items.item(from).kind {
            ItemKind::Struct => self
                .struct_def(from)
                .fields
                .iter()
                .map(|(_, t)| *t)
                .collect(),
            _ => self
                .variants_of(from)
                .into_iter()
                .flat_map(|(_, fields)| fields)
                .collect(),
        };
        let mut deps = Vec::new();
        for ty in fields {
            self.inline_adts(ty, &mut deps);
        }
        deps.into_iter().any(|dep| {
            dep == target || (seen.insert(dep) && self.stores_by_value(dep, target, seen))
        })
    }

    /// The structs and enums a value of `ty` holds inline. A pointer, a
    /// slice or a Vec keeps what it holds elsewhere, which breaks a cycle.
    fn inline_adts(&self, ty: Ty, out: &mut Vec<DefId>) {
        match self.types.kind(ty) {
            TyKind::Adt(def, _) => out.push(*def),
            TyKind::Tuple(parts) => parts.iter().for_each(|&p| self.inline_adts(p, out)),
            TyKind::Optional(inner) | TyKind::Result(inner) | TyKind::Array(inner, _) => {
                self.inline_adts(*inner, out)
            }
            _ => {}
        }
    }

    /// The parameters function `def` declares, and the first line of its
    /// declaration, for a note pointing there, unless std has it.
    fn params_of(&self, def: DefId) -> (&'a [Param], Option<Span>) {
        let decl = self.items.item(def).decl;
        let StatementKind::Function { params, .. } = &decl.kind else {
            unreachable!("a call is to a function")
        };
        let line = self.sources.first_line(decl.span);
        (params, (!self.sources.in_std(line)).then_some(line))
    }

    /// A function the prelude defines for the compiler's use.
    fn prelude_def(&self, name: &str) -> DefId {
        self.items
            .lookup_value(ModuleId::PRELUDE, name)
            .expect("the prelude defines it")
    }

    fn prelude_type(&mut self, name: &str) -> Ty {
        let def = self
            .items
            .lookup_type(ModuleId::PRELUDE, name)
            .expect("the prelude declares it");
        self.types.intern(TyKind::Adt(def, Vec::new()))
    }

    /// An instance of the prelude's non-generic function `name`.
    fn prelude_fn(&mut self, name: &str) -> FnId {
        let def = self.prelude_def(name);
        self.instance(def, Vec::new(), Span::default())
    }

    /// An already-instantiated prelude function `name`, if anything used it.
    fn instantiated_prelude(&self, name: &str) -> Option<FnId> {
        let def = self.items.lookup_value(ModuleId::PRELUDE, name)?;
        self.instances.get(&(def, Vec::new())).copied()
    }

    fn runtime(&mut self, has_tests: bool) -> Option<tir::Runtime> {
        let global = ModuleId::PRELUDE;
        let mut prelude_struct = |name: &str| {
            let def = self.items.lookup_type(global, name)?;
            let ty = self.types.intern(TyKind::Adt(def, Vec::new()));
            self.note_adt(ty, Span::default());
            Some((def, ty))
        };
        let (stream, stream_ty) = prelude_struct("OutStream")?;
        let (heap, heap_ty) = prelude_struct("Heap")?;
        let method = |this: &mut Self, owner: DefId, name: &str| {
            let def = this.items.method(owner, name)?;
            Some(this.instance(def, Vec::new(), Span::default()))
        };
        let opt_method = |this: &mut Self, need: bool, owner: DefId, name: &str| {
            need.then(|| method(this, owner, name)).flatten()
        };
        let write_all = self.prelude_fn("__zeru_write_all");
        let flush = method(self, stream, "flush")?;
        let end_line = method(self, stream, "end_line")?;
        let alloc = method(self, heap, "alloc")?;
        let realloc = method(self, heap, "realloc")?;
        let str_cmp = self.prelude_fn("__zeru_str_cmp");
        let string_cmp = self.prelude_fn("__zeru_string_cmp");
        let str_hash = self.prelude_fn("__zeru_str_hash");
        let string_hash = self.prelude_fn("__zeru_string_hash");
        let test_index = has_tests.then(|| self.prelude_fn("__zeru_test_index"));
        self.drain();
        let write_bytes = opt_method(self, self.prints.bytes, stream, "write_bytes");
        let write_int = opt_method(self, self.prints.int, stream, "write_int");
        let write_uint = opt_method(self, self.prints.uint, stream, "write_uint");
        let write_float = opt_method(self, self.prints.float, stream, "write_float");
        self.drain();
        let runtime = tir::Runtime {
            out_stream: stream_ty,
            write_bytes,
            write_all,
            write_int,
            write_uint,
            write_float,
            flush,
            end_line,
            heap: heap_ty,
            alloc,
            realloc,
            exit: self.instantiated_prelude("exit"),
            str_cmp,
            string_cmp,
            str_hash,
            string_hash,
            test_index,
            stack: self.instantiated_prelude("__zeru_stack"),
            globals: [
                ("os", "__zeru_env"),
                ("os", "__zeru_stdin"),
                ("term", "__zeru_term"),
            ]
            .into_iter()
            .filter_map(|(module, name)| {
                let def = self.items.std_def(module, name)?;
                let id = *self.instances.get(&(def, Vec::new()))?;
                Some((id, name))
            })
            .collect(),
        };
        Some(runtime)
    }

    /// Whether `def` is the program's entry point: `main` in the root file.
    fn is_main(&self, def: DefId) -> bool {
        let item = self.items.item(def);
        item.owner.is_none() && item.module == ModuleId::ROOT && item.name == "main"
    }
}

fn generics_of(decl: &Statement) -> &[TypeParameter] {
    match &decl.kind {
        StatementKind::Function { type_params, .. } | StatementKind::Struct { type_params, .. } => {
            type_params
        }
        _ => &[],
    }
}

/// The first of `names` that an earlier one repeats.
fn first_duplicate<'n>(names: impl IntoIterator<Item = &'n String>) -> Option<&'n String> {
    let mut seen = HashSet::new();
    names.into_iter().find(|&name| !seen.insert(name))
}

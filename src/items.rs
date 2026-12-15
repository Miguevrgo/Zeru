//! Every declaration in the program gets a [`DefId`], and every module a scope
//! mapping names to them. Names are resolved by looking them up, never by
//! rewriting the source, so a local can shadow an item and two modules can
//! both declare `min`. A module sees its own items, what it
//! imports and, last, the prelude; never the items of the file importing it.

use std::cell::RefCell;
use std::collections::{HashMap, HashSet};

use crate::ast::{Program, Statement, StatementKind};
use crate::errors::{Sources, Span, ZeruError};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct DefId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ModuleId(pub u32);

impl ModuleId {
    /// The prelude, part of every program: what it marks `pub` every module
    /// sees, and the rest only the standard library.
    pub const PRELUDE: ModuleId = ModuleId(0);
    /// The file being compiled.
    pub const ROOT: ModuleId = ModuleId(1);
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ItemKind {
    Fn,
    Struct,
    Enum,
    Trait,
    Const,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Namespace {
    Type,
    Trait,
    Value,
}

const NAMESPACES: [Namespace; 3] = [Namespace::Type, Namespace::Trait, Namespace::Value];

impl ItemKind {
    fn namespace(self) -> Namespace {
        match self {
            Self::Struct | Self::Enum => Namespace::Type,
            Self::Trait => Namespace::Trait,
            Self::Fn | Self::Const => Namespace::Value,
        }
    }
}

pub struct Item<'a> {
    pub name: String,
    pub kind: ItemKind,
    pub module: ModuleId,
    pub is_pub: bool,
    pub decl: &'a Statement,
    pub owner: Option<DefId>,
}

/// A parsed file, the path its importers name it by, and the module each of
/// its imports names, by its path. The prelude comes first and the root file
/// second; neither has a name.
pub struct SourceModule {
    pub name: Option<String>,
    pub program: Program,
    pub std: bool,
    pub imports: HashMap<String, usize>,
}

struct Module {
    name: Option<String>,
    std: bool,
    scope: HashMap<(Namespace, String), DefId>,
    imported: HashMap<String, ModuleId>,
    modules: HashMap<String, ModuleId>,
}

pub struct Items<'a> {
    pub items: Vec<Item<'a>>,
    sources: &'a Sources,
    modules: Vec<Module>,
    methods: HashMap<(DefId, String), DefId>,
    pub errors: Vec<ZeruError>,
    /// The imports of the program's own files, outside std.
    pub imports: Vec<(ModuleId, &'a Statement)>,
    /// Each module and the name it imported that a lookup went through.
    used: RefCell<HashSet<(ModuleId, String)>>,
}

impl<'a> Items<'a> {
    pub fn collect(sources: &'a [SourceModule], text: &'a Sources) -> Self {
        let mut items = Self {
            items: Vec::new(),
            sources: text,
            modules: Vec::new(),
            methods: HashMap::new(),
            errors: Vec::new(),
            imports: Vec::new(),
            used: RefCell::new(HashSet::new()),
        };
        for source in sources {
            let id = ModuleId(items.modules.len() as u32);
            items.modules.push(Module {
                name: source.name.clone(),
                std: source.std,
                scope: HashMap::new(),
                imported: HashMap::new(),
                modules: HashMap::new(),
            });
            for statement in &source.program.statements {
                items.declare(id, statement);
            }
        }
        for (at, source) in sources.iter().enumerate() {
            items.import(ModuleId(at as u32), source);
        }
        items
    }

    fn declare(&mut self, module: ModuleId, statement: &'a Statement) {
        let (kind, name) = match &statement.kind {
            StatementKind::Function { name, .. } => (ItemKind::Fn, name),
            StatementKind::Struct { name, .. } => (ItemKind::Struct, name),
            StatementKind::Enum { name, .. } => (ItemKind::Enum, name),
            StatementKind::Trait { name, .. } => (ItemKind::Trait, name),
            StatementKind::Var {
                name,
                is_const: true,
                ..
            } => (ItemKind::Const, name),
            StatementKind::VarTuple { .. } => {
                self.errors.push(ZeruError::semantic(
                    "Tuple destructuring is only available inside functions",
                    statement.span,
                ));
                return;
            }
            _ => return,
        };
        let shown = self.qualified(module, name);
        let key = (kind.namespace(), name.clone());
        if let Some(&first) = self.modules[module.0 as usize].scope.get(&key) {
            let message = match kind {
                _ if name.starts_with('#') => return,
                ItemKind::Fn if name.starts_with('!') => {
                    format!("Test '{}' is already defined", &name[1..])
                }
                ItemKind::Struct | ItemKind::Enum => format!("Type '{shown}' is already defined"),
                ItemKind::Trait => format!("Trait '{shown}' is already defined"),
                ItemKind::Fn => format!("Function '{shown}' is already defined"),
                ItemKind::Const => format!("'{shown}' is already defined"),
            };
            return self.defined_twice(message, first, statement.span);
        }
        let def = self.push(Item {
            name: shown.clone(),
            kind,
            module,
            is_pub: statement.is_pub,
            decl: statement,
            owner: None,
        });
        self.modules[module.0 as usize].scope.insert(key, def);

        let StatementKind::Struct { methods, .. } = &statement.kind else {
            return;
        };
        for method in methods {
            let StatementKind::Function { name, .. } = &method.kind else {
                continue;
            };
            let full = format!("{shown}::{name}");
            if let Some(&first) = self.methods.get(&(def, name.clone())) {
                let message = format!("Function '{full}' is already defined");
                self.defined_twice(message, first, method.span);
                continue;
            }
            let method_def = self.push(Item {
                name: full,
                kind: ItemKind::Fn,
                module,
                is_pub: method.is_pub,
                decl: method,
                owner: Some(def),
            });
            self.methods.insert((def, name.clone()), method_def);
        }
    }

    /// Report the item declared at `again` that `first` already defines.
    fn defined_twice(&mut self, message: String, first: DefId, again: Span) {
        let first = self.sources.first_line(self.item(first).decl.span);
        let mut error = ZeruError::semantic(message, self.sources.first_line(again));
        error
            .note("first defined here", first)
            .help("rename one of them");
        self.errors.push(error);
    }

    fn push(&mut self, item: Item<'a>) -> DefId {
        self.items.push(item);
        DefId(self.items.len() as u32 - 1)
    }

    fn qualified(&self, module: ModuleId, name: &str) -> String {
        match self.module_name(module) {
            Some(module) => format!("{module}::{name}"),
            None => name.to_string(),
        }
    }

    /// `import a.b;` lets the importer say `b::x`, and `import a.b::{x, y}`
    /// also `x` for `b::x`.
    fn import(&mut self, module: ModuleId, source: &'a SourceModule) {
        for statement in &source.program.statements {
            let StatementKind::Import { path, symbols } = &statement.kind else {
                continue;
            };
            let short = path.last().cloned().unwrap_or_default();
            let Some(&target) = source.imports.get(&path.join(".")) else {
                continue;
            };
            let target = ModuleId(target as u32);
            if !source.std {
                self.imports.push((module, statement));
            }
            self.modules[module.0 as usize]
                .modules
                .insert(short.clone(), target);
            for symbol in symbols.iter().flatten() {
                let found: Vec<DefId> = NAMESPACES
                    .into_iter()
                    .filter_map(|ns| {
                        self.modules[target.0 as usize]
                            .scope
                            .get(&(ns, symbol.clone()))
                            .copied()
                    })
                    .collect();
                if found.is_empty() {
                    let at = self.sources.word_in(statement.span, symbol);
                    let names: Vec<String> = self.modules[target.0 as usize]
                        .scope
                        .iter()
                        .filter(|(_, def)| self.item(**def).is_pub)
                        .map(|((_, name), _)| name.clone())
                        .collect();
                    let mut error = ZeruError::semantic(
                        format!("Module '{short}' has no '{symbol}'"),
                        at.unwrap_or(statement.span),
                    );
                    crate::check::suggest::did_you_mean(&mut error, symbol, &names, at);
                    self.errors.push(error);
                    continue;
                }
                let declared_here = NAMESPACES.into_iter().find_map(|ns| {
                    self.modules[module.0 as usize]
                        .scope
                        .get(&(ns, symbol.clone()))
                        .copied()
                });
                if let Some(local) = declared_here {
                    let mut error = ZeruError::semantic(
                        format!("'{symbol}' is imported from '{short}' and also declared here"),
                        statement.span,
                    );
                    let decl = self.sources.first_line(self.item(local).decl.span);
                    error.note(format!("'{symbol}' is declared here"), decl);
                    self.errors.push(error);
                    continue;
                }
                if let Some(&other) = self.modules[module.0 as usize].imported.get(symbol) {
                    let other = self.module_name(other).unwrap_or_default();
                    self.errors.push(ZeruError::semantic(
                        format!("'{symbol}' is already imported from '{other}'"),
                        statement.span,
                    ));
                    continue;
                }
                let private: Vec<ZeruError> = found
                    .into_iter()
                    .filter(|&def| !self.visible(def, module))
                    .map(|def| self.private_error(def, statement.span))
                    .collect();
                self.errors.extend(private);
                self.modules[module.0 as usize]
                    .imported
                    .insert(symbol.clone(), target);
            }
        }
    }

    pub fn item(&self, def: DefId) -> &Item<'a> {
        &self.items[def.0 as usize]
    }

    pub fn is_std(&self, def: DefId) -> bool {
        self.std_module(self.item(def).module)
    }

    pub fn std_module(&self, module: ModuleId) -> bool {
        self.modules[module.0 as usize].std
    }

    /// The name of `def` as a program calls it: the prelude's functions
    /// behind the methods of `str`, `Vec` and `String` by those methods,
    /// and std's types and their methods without their module, as they are
    /// imported by name.
    pub fn shown(&self, def: DefId) -> String {
        let item = self.item(def);
        let name = &item.name;
        let module = self
            .std_module_of(def)
            .filter(|_| {
                matches!(
                    item.kind,
                    ItemKind::Struct | ItemKind::Enum | ItemKind::Trait
                ) || item.owner.is_some()
            })
            .map(|module| format!("{module}::"));
        let name = module
            .and_then(|module| name.strip_prefix(&module))
            .unwrap_or(name);
        let owners = [
            ("__zeru_str_", "str"),
            ("__zeru_vec_", "Vec"),
            ("__zeru_string_", "String"),
        ];
        owners
            .iter()
            .find_map(|(prefix, owner)| Some(format!("{owner}.{}", name.strip_prefix(prefix)?)))
            .unwrap_or_else(|| name.to_string())
    }

    pub fn method(&self, owner: DefId, name: &str) -> Option<DefId> {
        self.methods.get(&(owner, name.to_string())).copied()
    }

    pub fn methods_of(&self, owner: DefId) -> impl Iterator<Item = DefId> + '_ {
        let StatementKind::Struct { methods, .. } = &self.item(owner).decl.kind else {
            unreachable!("only a struct has methods")
        };
        methods.iter().filter_map(move |method| match &method.kind {
            StatementKind::Function { name, .. } => self.method(owner, name),
            _ => None,
        })
    }

    /// The last part of the path of `module`, which its items are named by.
    fn module_name(&self, module: ModuleId) -> Option<&str> {
        let name = self.modules[module.0 as usize].name.as_deref()?;
        name.rsplit('.').next()
    }

    /// The item `path` names from inside `from`: `x`, or `module::x` of a
    /// module `from` imports. A name is its own item, else one it imports,
    /// else the prelude's.
    fn lookup(&self, from: ModuleId, namespace: Namespace, path: &str) -> Option<DefId> {
        let here = &self.modules[from.0 as usize];
        let in_module = |module: ModuleId, name: &str| {
            self.modules[module.0 as usize]
                .scope
                .get(&(namespace, name.to_string()))
                .copied()
        };
        if let Some((module, name)) = path.split_once("::") {
            let found = in_module(*here.modules.get(module)?, name);
            self.used.borrow_mut().insert((from, module.to_string()));
            return found;
        }
        if let Some(def) = in_module(from, path) {
            return Some(def);
        }
        if let Some(&module) = here.imported.get(path) {
            self.used.borrow_mut().insert((from, path.to_string()));
            return in_module(module, path);
        }
        in_module(ModuleId::PRELUDE, path).filter(|&def| self.visible(def, from))
    }

    /// The full name of a module of the program, outside std, whose last
    /// part is `short`, as another file imports it.
    pub fn program_module(&self, short: &str) -> Option<&str> {
        self.modules
            .iter()
            .filter(|module| !module.std)
            .filter_map(|module| module.name.as_deref())
            .find(|name| name.rsplit('.').next() == Some(short))
    }

    pub fn std_def(&self, module: &str, name: &str) -> Option<DefId> {
        let id = self.modules.iter().enumerate().find_map(|(i, m)| {
            let id = ModuleId(i as u32);
            (m.std && self.module_name(id) == Some(module)).then_some(id)
        })?;
        self.lookup_value(id, name)
    }

    /// The last part of the name of `def`'s module when it is one of std's,
    /// as "simd".
    pub fn std_module_of(&self, def: DefId) -> Option<&str> {
        let module = self.item(def).module;
        self.module_name(module)
            .filter(|_| self.modules[module.0 as usize].std)
    }

    pub fn import_used(&self, module: ModuleId, name: &str) -> bool {
        self.used.borrow().contains(&(module, name.to_string()))
    }

    pub fn imported_module(&self, from: ModuleId, name: &str) -> Option<ModuleId> {
        self.modules[from.0 as usize].modules.get(name).copied()
    }

    /// The names of the items of `kind` code in `from` names unqualified,
    /// or with `public`, the public ones `from` itself declares.
    pub fn names_of(&self, from: ModuleId, kind: ItemKind, public: bool) -> Vec<String> {
        let mut names: Vec<String> = self
            .items
            .iter()
            .enumerate()
            .filter(|(_, item)| item.kind == kind && item.owner.is_none())
            .filter(|&(at, item)| match public {
                true => item.module == from && item.is_pub,
                false => {
                    item.module == from
                        || item.module == ModuleId::PRELUDE && self.visible(DefId(at as u32), from)
                }
            })
            .map(|(_, item)| {
                item.name
                    .rsplit("::")
                    .next()
                    .unwrap_or(&item.name)
                    .to_string()
            })
            .collect();
        if !public {
            names.extend(self.modules[from.0 as usize].imported.keys().cloned());
        }
        names
    }

    pub fn lookup_type(&self, from: ModuleId, path: &str) -> Option<DefId> {
        self.lookup(from, Namespace::Type, path)
    }

    pub fn lookup_value(&self, from: ModuleId, path: &str) -> Option<DefId> {
        self.lookup(from, Namespace::Value, path)
    }

    pub fn lookup_trait(&self, from: ModuleId, path: &str) -> Option<DefId> {
        self.lookup(from, Namespace::Trait, path)
    }

    /// Whether code in `from` may name `def`: anything public, anything of
    /// its own module, and the prelude's private items from a module of the
    /// standard library.
    pub fn visible(&self, def: DefId, from: ModuleId) -> bool {
        let item = self.item(def);
        item.is_pub
            || item.module == from
            || item.module == ModuleId::PRELUDE && self.modules[from.0 as usize].std
    }

    /// The error for using `def` where it is not visible, with the `pub`
    /// that makes it visible unless the standard library keeps it private.
    pub fn private_error(&self, def: DefId, span: Span) -> ZeruError {
        let item = self.item(def);
        let module = match self.module_name(item.module) {
            Some(module) => format!("module '{module}'"),
            None => String::from("the main file"),
        };
        let mut error =
            ZeruError::semantic(format!("'{}' is private to {module}", item.name), span);
        let decl = self.sources.first_line(item.decl.span);
        error.note("declared here, without pub", decl);
        if !self.modules[item.module.0 as usize].std {
            error
                .help("mark it pub to use it outside its module")
                .fix(Span::new(decl.start, decl.start), "pub ");
        }
        error
    }
}

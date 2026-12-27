//! Declarator documentation (`#|` leading, `#=` trailing) as parser output.
//!
//! The parser attaches every declarator doc comment to the declaration it
//! documents (`parser::decl_doc`, ADR-0136). What it hands the rest of the
//! interpreter is described here:
//!
//! - [`DocSlot`] — the doc text on an anonymous code node (`anon sub`,
//!   `sub { }`, a block used as a value). The node itself carries it, the
//!   compiler copies it onto the closure's `CompiledCode`, and `.WHY` on the
//!   resulting code object reads it from there.
//! - [`DocComment`] — one documented declaration of a compilation unit, in
//!   source order, keyed by the structural name `.WHY` and the `$=pod`
//!   builder look a named declaration up by (`&name`, `Class::method`,
//!   `Class::$!attr`, `&routine::$param`, `Name/role.1`, `&name/multi.0`).

/// The text of one declaration's doc comments.
#[derive(Clone, Debug, Default, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub struct DeclDoc {
    /// The `#|` comments written before the declaration, joined by a space.
    pub leading: Option<String>,
    /// The `#=` comments written after it, joined by a space.
    pub trailing: Option<String>,
    /// The `#|` comments one by one (rakudo's `Doc::Declarator.leading`).
    #[serde(default)]
    pub leading_lines: Vec<String>,
    /// The `#=` comments one by one.
    #[serde(default)]
    pub trailing_lines: Vec<String>,
    /// Where the comments are written: from the first one's `#` to the end
    /// of the last one's text (rakudo's `Doc::Declarator` origin), as source
    /// byte offsets.
    #[serde(default)]
    pub span: Option<(u32, u32)>,
}

/// The text `.WHY` answers for a declarator comment written as `raw`: each
/// line trimmed, the non-empty ones joined by a space (rakudo:
/// `#={  a\n  b   c }` is `"a b   c"`).
// Cost: O(n), n = length of `raw`.
pub fn normalize_doc_text(raw: &str) -> String {
    raw.lines()
        .map(str::trim)
        .filter(|l| !l.is_empty())
        .collect::<Vec<_>>()
        .join(" ")
}

/// rakudo's `RAKUDO_POD_DECL_BLOCK_USER_FORMAT`: when that environment
/// variable is true, the leading text keeps each `#|` comment's own
/// formatting -- the comments chomped and the non-empty ones joined by a
/// newline -- instead of the normalized single line (rakudo's
/// `LegacyPodify`, `$ast.leading>>.chomp.grep(?*).join("\n")`). `None` when
/// the variable is not set, or false as Raku reads it (`""`, `"0"`).
// Cost: O(n), n = total length of `comments`.
pub fn leading_user_format<S: AsRef<str>>(comments: &[S]) -> Option<String> {
    let flag = std::env::var_os("RAKUDO_POD_DECL_BLOCK_USER_FORMAT")?;
    if flag.is_empty() || flag == "0" {
        return None;
    }
    Some(
        comments
            .iter()
            .map(|c| c.as_ref().trim_end_matches(['\n', '\r']))
            .filter(|c| !c.is_empty())
            .collect::<Vec<_>>()
            .join("\n"),
    )
}

impl DeclDoc {
    /// The leading text `Pod::Block::Declarator` carries: [`Self::leading`],
    /// or the comments as written under [`leading_user_format`].
    pub fn leading_text(&self) -> Option<String> {
        let leading = self.leading.as_ref()?;
        Some(leading_user_format(&self.leading_lines).unwrap_or_else(|| leading.clone()))
    }

    pub fn is_empty(&self) -> bool {
        self.leading.is_none() && self.trailing.is_none()
    }

    /// `Pod::Block::Declarator.contents`: leading and trailing joined by a
    /// newline.
    pub fn contents(&self) -> String {
        match (&self.leading, &self.trailing) {
            (Some(l), Some(t)) => format!("{l}\n{t}"),
            (Some(l), None) => l.clone(),
            (None, Some(t)) => t.clone(),
            (None, None) => String::new(),
        }
    }
}

/// The declarator documentation of an anonymous code node.
///
/// Which comments document a declaration is only known once the whole
/// compilation unit is parsed (a `#|` documents the *next* declaration,
/// wherever it starts), but the node is built -- and memoized, and cloned --
/// long before that. So the parser gives the node an empty slot, keeps a
/// handle to it, and fills it exactly once when the unit's parse completes
/// (`parser::decl_doc::finish_unit`); every clone of the node shares the one
/// slot, and so does the code compiled from it: the value of a `constant` is
/// compiled during the parse. Nothing reads a slot before the parse ends. It
/// serializes, hashes and compares as its content.
#[derive(Clone, Debug, Default)]
pub struct DocSlot(Option<std::sync::Arc<std::sync::OnceLock<DeclDoc>>>);

impl DocSlot {
    /// A slot the parser fills in later.
    pub fn pending() -> Self {
        Self(Some(std::sync::Arc::default()))
    }

    /// Fill the slot; a second fill is ignored.
    pub fn fill(&self, doc: DeclDoc) {
        if let Some(cell) = &self.0
            && !doc.is_empty()
        {
            let _ = cell.set(doc);
        }
    }

    pub fn get(&self) -> Option<&DeclDoc> {
        self.0.as_ref().and_then(|cell| cell.get())
    }
}

impl PartialEq for DocSlot {
    fn eq(&self, other: &Self) -> bool {
        self.get() == other.get()
    }
}

impl std::hash::Hash for DocSlot {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.get().hash(state);
    }
}

impl serde::Serialize for DocSlot {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        self.get().serialize(serializer)
    }
}

impl<'de> serde::Deserialize<'de> for DocSlot {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let doc = Option::<DeclDoc>::deserialize(deserializer)?;
        Ok(match doc {
            Some(doc) => {
                let slot = Self::pending();
                slot.fill(doc);
                slot
            }
            None => Self::default(),
        })
    }
}

/// Kind of declaration a doc comment is attached to.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub enum DocDeclKind {
    /// class, module, package, grammar, role, enum, subset
    #[default]
    Package,
    /// sub, method, submethod, proto, and an anonymous routine
    Sub,
    /// token, rule, regex
    GrammarRule,
    /// has $.attr
    Attr,
    /// a documented parameter
    Param,
    /// a block used as a value (`my $b = {; ... }`)
    Block,
    /// a `my`/`our`/`state` variable. Nothing at run time reads a variable's
    /// documentation: the table the runtime installs leaves these out, and
    /// only the RakuAST model (`Str.AST`, `named_docs`) uses them.
    Variable,
}

/// The declaration of a documented parameter: what its `WHEREFORE` in `$=pod`
/// shows.
#[derive(Clone, Debug, serde::Serialize, serde::Deserialize)]
pub struct DocParam {
    pub def: crate::ast::ParamDef,
    /// Whether it belongs to a block or a declared list (`my ($a, $b)`), whose
    /// untyped parameters are `Mu`, and not to a routine.
    pub in_block: bool,
}

impl PartialEq for DocParam {
    fn eq(&self, other: &Self) -> bool {
        // A `ParamDef` has no equality of its own.
        self.in_block == other.in_block && format!("{:?}", self.def) == format!("{:?}", other.def)
    }
}

impl Eq for DocParam {}

/// One documented declaration of a compilation unit.
#[derive(Clone, Debug, Default, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub struct DocComment {
    pub doc: DeclDoc,
    /// The declaration's own name (a package's qualified name, `&sub`,
    /// `Class::method`, `Class::$!attr`, a parameter's sigiled name).
    pub wherefore_name: String,
    /// The key this comment is filed under: `wherefore_name`, uniquified where
    /// one name covers several declarations (`&mm/multi.1`, `R/role.1`) and
    /// scoped to its owner for a parameter (`&doc-sub::$a`). The `$=pod`
    /// builder files the concrete declarant values under the same keys.
    pub key: String,
    pub kind: DocDeclKind,
    /// A `proto` declaration.
    pub is_proto: bool,
    /// The routine's return type (`anon Str sub {}` has `Str`).
    pub return_type: Option<String>,
    /// For a routine: `Method` or `Submethod` when it is one.
    pub callable_type_override: Option<String>,
    /// True for an anonymous routine or block: it has no name to be found
    /// by, so `.WHY` reaches it through the code object instead (see
    /// [`DeclDoc`]), and only `$=pod` lists it here.
    pub is_anonymous: bool,
    /// The source offset the declaration starts at (`Str.AST` places the docs
    /// on the node that starts there).
    #[serde(default)]
    pub start: usize,
    /// For a routine, the line its declaration starts on, and for a
    /// parameter that of its routine (0 when unknown): two same-named
    /// routines of sibling scopes share a key, and `.WHY` tells them, and
    /// their parameters, apart by the routine's own `.line`.
    #[serde(default)]
    pub line: usize,
    /// For a type, how many types of its name the unit declares before it,
    /// and for an attribute that of its class (`None` when unknown): the types
    /// of sibling scopes share a name, and `.WHY` tells them apart by it.
    #[serde(default)]
    pub nth: Option<usize>,
    /// For a parameter the parser read, its declaration.
    #[serde(default)]
    pub param: Option<Box<DocParam>>,
}

impl DocComment {
    /// The key of the routine a documented parameter belongs to; empty for a
    /// variable of a declared list.
    // Cost: O(n), n = length of the key.
    pub fn owner_key(&self) -> Option<&str> {
        let owner = self.key.strip_suffix(self.wherefore_name.as_str())?;
        Some(owner.strip_suffix("::").unwrap_or(owner))
    }
}

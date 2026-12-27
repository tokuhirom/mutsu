//! The supported entry points of the parser (ADR-21905 D9 and Amendment 1).
//!
//! [`parse`] reads Raku source into a RakuAST tree, the tree Rakudo's
//! `Str.AST` builds, without running any of it: no `BEGIN` phaser runs, no
//! `use`d module is loaded and no `CHECK` phaser rewrites the tree. The tree
//! is a [`RakuAstNode`] (a `RakuAST::StatementList`), which [`walk`] visits
//! and [`Parsed::to_json`] renders in the shape documented on
//! [`crate::json_dump`].
//!
//! The API is unstable: it follows the interpreter's (ADR-20842 D1) and
//! changes without deprecation. Everything else this crate makes `pub` is for
//! the `mutsu` interpreter's own use.
//!
//! The parser can overflow the native stack on deeply nested input and is not
//! yet free of panics. Parse on a thread with a large stack, arm the stack
//! guard for it with [`arm_stack_guard`], and catch panics
//! (`std::panic::catch_unwind`), as `mutsu::analysis::check` does.
//!
//! ```
//! let parsed = mutsu_syntax::parse("say 1 + 2;", &mutsu_syntax::ParseOptions::default());
//! assert!(parsed.diagnostics.is_empty());
//! let tree = parsed.tree().expect("a statement list");
//! assert_eq!(tree.class.printed_name(), "RakuAST::StatementList");
//! ```

use crate::rakuast::item::Item;
use crate::rakuast::{RakuAstFieldValue, RakuAstNode};

/// How [`parse`] reads its source. New options are added as fields with a
/// default.
#[derive(Debug, Clone)]
#[non_exhaustive]
pub struct ParseOptions {
    /// Resolve the tree's lookups, as rakudo does before `CHECK`: each
    /// `RakuAST::Var::Lexical` and call then names the declaration it reads
    /// ([`RakuAstNode::resolution`]). Off by default; it costs one more walk.
    pub resolve_lookups: bool,
    /// Look the modules the source uses up in the file system (`use lib` and
    /// the other search paths) and read the names they export. On by default:
    /// an imported operator can only be parsed when its declaration was read.
    ///
    /// When off, [`parse`] reads no file, so its result depends on the source
    /// alone, not on the current directory. A `use Foo` is then treated like
    /// one whose module is not found, except for the modules built into this
    /// crate (`Test`, `NativeCall`, ...). No module code runs either way.
    pub module_scan: bool,
}

impl Default for ParseOptions {
    // Cost: O(1).
    fn default() -> Self {
        Self {
            resolve_lookups: false,
            module_scan: true,
        }
    }
}

impl ParseOptions {
    /// [`ParseOptions::module_scan`] set to `on`.
    // Cost: O(1).
    pub fn with_module_scan(mut self, on: bool) -> Self {
        self.module_scan = on;
        self
    }

    /// [`ParseOptions::resolve_lookups`] set to `on`.
    // Cost: O(1).
    pub fn with_resolve_lookups(mut self, on: bool) -> Self {
        self.resolve_lookups = on;
        self
    }
}

/// A problem [`parse`] found in the source.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Diagnostic {
    /// The 1-based line it was found on, when the parser knows it.
    pub line: Option<usize>,
    /// The character offset into the source it was found at, when the parser
    /// knows it.
    pub from: Option<usize>,
    /// The message, as `mutsu` reports it.
    pub message: String,
}

/// The result of [`parse`]: the RakuAST tree and what went wrong.
#[derive(Debug)]
pub struct Parsed {
    tree: Option<Item>,
    /// The parse errors, in source order. When there are any, the tree holds
    /// the statements the parser could read, the others skipped.
    pub diagnostics: Vec<Diagnostic>,
}

impl Parsed {
    /// The unit's `RakuAST::StatementList`; `None` when not even a partial
    /// tree could be built.
    // Cost: O(1).
    pub fn tree(&self) -> Option<&RakuAstNode> {
        self.tree.as_ref()?.node_of()
    }

    /// The tree and the diagnostics as JSON:
    /// `{"tree": NODE | null, "errors": [{"line": N | null, "from": N | null, "message": S}]}`,
    /// each node as [`crate::json_dump`] describes.
    // Cost: O(n), n = nodes of the tree.
    pub fn to_json(&self) -> serde_json::Value {
        let errors: Vec<serde_json::Value> = self
            .diagnostics
            .iter()
            .map(|d| serde_json::json!({ "line": d.line, "from": d.from, "message": d.message }))
            .collect();
        let tree = self.tree().map_or(
            serde_json::Value::Null,
            crate::rakuast::json_dump::node_json,
        );
        serde_json::json!({ "tree": tree, "errors": errors })
    }
}

/// Arm the parser's native stack guard for the current thread, whose stack is
/// `stack_size` bytes: deep input then fails with an error instead of
/// overflowing the stack. Without it the parser stops nesting at a small
/// fixed depth.
// Cost: O(1).
pub fn arm_stack_guard(stack_size: usize) {
    crate::native_stack::init_thread_stack_floor(stack_size);
}

/// Parse `source` into its RakuAST tree without executing anything.
///
/// A strict parse is tried first. When it fails, the recovering parse skips
/// each statement it cannot read and the tree is built from the rest, so a
/// file with one unsupported construct still yields most of its tree; every
/// failure is listed in [`Parsed::diagnostics`].
// Cost: O(n), n = length of the source (the parse dominates).
pub fn parse(source: &str, options: &ParseOptions) -> Parsed {
    let _no_module_files =
        (!options.module_scan).then(crate::parser::module_files::NoModuleFiles::enter);
    let mut parsed = parse_unresolved(source);
    if options.resolve_lookups {
        parsed.tree = parsed.tree.map(crate::rakuast::resolve_unit_tree);
    }
    parsed
}

// Cost: O(n), n = length of the source (the parse dominates).
fn parse_unresolved(source: &str) -> Parsed {
    crate::standalone_host::install();
    let _no_execute = crate::parser::no_execute::NoExecuteGuard::enter();
    let names = crate::scope::NameScope::default();
    let no_check = &crate::rakuast::no_unit_check;
    match crate::rakuast::str_dot_ast_checked(&names, source, no_check) {
        Ok(tree) => Parsed {
            tree: Some(tree),
            diagnostics: Vec::new(),
        },
        Err(strict) => {
            let _origins_wanted = crate::parser::term_origins::Wanted::enter();
            let (stmts, _finish, recovered) =
                crate::parser::parse_program_recovering_unfinalized(source);
            let mut diagnostics = vec![diagnostic(&strict, source)];
            diagnostics.extend(
                recovered
                    .iter()
                    .filter(|e| e.line() != strict.line())
                    .map(|e| diagnostic(e, source)),
            );
            let unit_docs = crate::parser::decl_doc::take_unit_docs();
            let tree = crate::rakuast::statement_list_of_stmts(
                &names, source, stmts, unit_docs, no_check, None,
            );
            let tree = match tree {
                Ok(tree) => Some(tree),
                Err(e) => {
                    diagnostics.push(diagnostic(&e, source));
                    None
                }
            };
            Parsed { tree, diagnostics }
        }
    }
}

/// A failure as a diagnostic; its line comes from its offset when the parser
/// recorded only that.
// Cost: O(m + p), m = length of the message, p = the offset.
fn diagnostic(failure: &crate::ast::parse_failure::ParseFailure, source: &str) -> Diagnostic {
    let from = failure.parse_pos();
    let line = failure.line().or_else(|| {
        let at = from?;
        Some(source.chars().take(at).filter(|&c| c == '\n').count() + 1)
    });
    Diagnostic {
        line,
        from,
        message: failure.message.to_string(),
    }
}

/// Visit `node` and every node below it, parents first, with each node's
/// depth below `node` (0 for `node` itself). The children are the nodes in
/// the node's fields, in field order: a field's node, the nodes of a list
/// field, and the node a `config` pair holds.
// Cost: O(n), n = nodes of the tree.
pub fn walk(node: &RakuAstNode, visit: &mut dyn FnMut(&RakuAstNode, usize)) {
    walk_at(node, 0, visit);
}

// Cost: O(n), n = nodes below `node`.
fn walk_at(node: &RakuAstNode, depth: usize, visit: &mut dyn FnMut(&RakuAstNode, usize)) {
    visit(node, depth);
    for field in &node.fields {
        match &field.value {
            RakuAstFieldValue::Node(item) => walk_item(item, depth + 1, visit),
            RakuAstFieldValue::List(items) => {
                for item in items.iter() {
                    walk_item(item, depth + 1, visit);
                }
            }
            RakuAstFieldValue::Adverb(_) => {}
        }
    }
}

// Cost: O(n), n = nodes below `item`.
fn walk_item(item: &Item, depth: usize, visit: &mut dyn FnMut(&RakuAstNode, usize)) {
    if let Some(node) = item.node_of() {
        walk_at(node, depth, visit);
        return;
    }
    match item {
        Item::Pair(pair) => walk_item(&pair.1, depth, visit),
        Item::List(items) => {
            for item in items.iter() {
                walk_item(item, depth, visit);
            }
        }
        _ => {}
    }
}

impl RakuAstNode {
    /// The declaration this lookup resolves to, when the tree was parsed with
    /// [`ParseOptions::resolve_lookups`] and the lookup found one: for a
    /// variable, the very `VarDeclaration::Simple` or `ParameterTarget::Var`
    /// node of the tree.
    // Cost: O(1).
    pub fn resolution(&self) -> Option<&RakuAstNode> {
        self.origin.2.as_ref()?.node_of()
    }

    /// The character range `from..to` of the source the parser read this node
    /// from, when it has one.
    // Cost: O(1).
    pub fn source_range(&self) -> Option<(usize, usize)> {
        let origin = self.origin.0.as_ref()?;
        let from = usize::try_from(origin.attr_int("from")?).ok()?;
        let to = usize::try_from(origin.attr_int("to")?).ok()?;
        Some((from, to))
    }
}

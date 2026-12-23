//! `use` / `no` statements across the RakuAST boundary.
//!
//! Measured against rakudo 2026.09, a `use` statement is one of three nodes:
//!
//! - `RakuAST::Pragma` for a core pragma (`use strict`, `use lib "lib"`,
//!   `use variables :D`), with `off => True` for its `no` form;
//! - `RakuAST::Statement::LanguageVersion` for `use v6.d`;
//! - `RakuAST::Statement::Use` for every other module, including
//!   `experimental` and `newline`.
//!
//! The parser keeps import tags (`:ALL`) apart from any other `use` argument,
//! while raku has a single `argument` expression: one `ColonPair::True` per
//! tag, a comma list for several. Both directions translate between the two.

use super::lower::{leaf_str, list_field, lower_expr, named_child, positional_leaf};
use super::name_parts::{self, NameShape};
use super::view::{leaf_field, name_from_identifier, node_field, plain_infix, view_expr};
use super::{RakuAstClass, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::ast::parse_failure::ParseFailure;
use crate::ast::{Expr, Stmt};
use crate::rakuast::{Item, ItemView};
use crate::scope::NameScope;
use crate::symbol::Symbol;

/// The core pragmas that rakudo represents as `RakuAST::Pragma`.
pub(super) fn is_pragma_name(name: &str) -> bool {
    matches!(
        name,
        "strict"
            | "fatal"
            | "nqp"
            | "soft"
            | "MONKEY"
            | "MONKEY-GUTS"
            | "MONKEY-TYPING"
            | "MONKEY-SEE-NO-EVAL"
            | "dynamic-scope"
            | "isms"
            | "precompilation"
            | "worries"
            | "trace"
            | "internals"
            | "lib"
    )
}

/// `use v6.d` -> `Statement::LanguageVersion`, holding the version as written.
// Cost: O(n), n = length of the version text.
pub(super) fn view_language_version(version: &str) -> RakuAstNode {
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::StatementLanguageVersion,
        fields: vec![leaf_field(
            None,
            Item::from(crate::ast::Literal::version(version)),
        )],
    }
}

/// `use MODULE [ARG | :TAG...]` -> `Pragma` or `Statement::Use`.
pub(super) fn view_use(
    names: &NameScope,
    module: &str,
    arg: Option<&Expr>,
    tags: &[String],
    condition: Option<&Expr>,
    (if_imports, imports): (&[String], &[String]),
) -> Result<RakuAstNode, ParseFailure> {
    // The smiley pragmas (`use variables :D`): the parser keeps the smiley as
    // a `":D"` string argument, which only the colonpair spelling produces (a
    // written string is a parse error), and rakudo's node is
    // `Pragma(argument => ColonPair::True("D"))`.
    if is_smiley_pragma(module) {
        let smiley = match arg {
            Some(Expr::Literal(value)) if tags.is_empty() && condition.is_none() => value
                .as_str()
                .and_then(|text| text.strip_prefix(':'))
                .filter(|smiley| matches!(*smiley, "D" | "U" | "_"))
                .map(str::to_string),
            _ => None,
        };
        let Some(smiley) = smiley else {
            return Err(super::view::unsupported("smiley pragma"));
        };
        let mut node = pragma_node(module);
        node.fields
            .push(node_field(Some("argument"), colonpair_true(&smiley)));
        return Ok(node);
    }
    // `use Foo:from<NQP>`: the parser splits the `:from` adverb of the module
    // name into an argument and a tag; rakudo keeps it on the name.
    let from_spelling = match (arg.map(Expr::peel_parens), tags) {
        (Some(Expr::Literal(v)), [tag]) if tag == "from" && !is_pragma_name(module) => v
            .as_str()
            .filter(|text| !text.is_empty() && !text.contains(['<', '>', ' ', '\'', '"', '\\']))
            .map(str::to_string),
        _ => None,
    };
    // `use Encode:from<Perl5> <encode decode>`: the parser keeps the
    // language as a `from<LANG>` tag beside `from` and the argument as is.
    let tagged_language = match tags {
        [from, tagged] if from == "from" => tagged
            .strip_prefix("from<")
            .and_then(|rest| rest.strip_suffix('>'))
            .map(str::to_string),
        _ => None,
    };
    // `use lib:from<Perl5>`: a foreign-language `use` of a pragma's name is a
    // module use, not the pragma.
    let foreign_pragma = from_spelling.is_none()
        && tagged_language.is_none()
        && is_pragma_name(module)
        && match (arg.map(Expr::peel_parens), tags) {
            (Some(Expr::Literal(v)), [tag]) => {
                tag == "from" && v.as_str().is_some_and(|text| !text.is_empty())
            }
            _ => false,
        };
    let (from_text, arg, tags) = if let Some(language) = tagged_language {
        (Some(language), arg, &[][..])
    } else if foreign_pragma {
        let language = arg.map(Expr::peel_parens).and_then(|a| match a {
            Expr::Literal(v) => v.as_str().map(str::to_string),
            _ => None,
        });
        (language, None, &[][..])
    } else if from_spelling.is_some() {
        (from_spelling, None, &[][..])
    } else {
        (None, arg, tags)
    };
    let argument = use_argument(names, arg, tags)?;
    let mut node = if is_pragma_name(module) && from_text.is_none() {
        pragma_node(module)
    } else {
        RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::StatementUse,
            fields: vec![node_field(
                Some("module-name"),
                from_text.as_deref().map_or_else(
                    || name_from_identifier(module),
                    |text| name_with_from(module, text),
                ),
            )],
        }
    };
    if let Some(argument) = argument {
        node.fields.push(node_field(Some("argument"), argument));
    }
    if let Some(condition) = condition {
        node.fields.push(node_field(
            Some("source-if-condition"),
            view_expr(names, condition)?,
        ));
    }
    if !if_imports.is_empty() {
        node.fields.push(RakuAstField {
            name: Some("source-if-imports"),
            value: RakuAstFieldValue::List(
                if_imports
                    .iter()
                    .map(|name| Item::str(name.clone()))
                    .collect(),
            ),
        });
    }
    // What the import binds in the enclosing scope, which a CHECK-time
    // resolver reads (`resolve::scope`); hidden like the `if` provenance.
    if !imports.is_empty() {
        node.fields.push(RakuAstField {
            name: Some(SOURCE_IMPORTS),
            value: RakuAstFieldValue::List(
                imports.iter().map(|name| Item::str(name.clone())).collect(),
            ),
        });
    }
    Ok(node)
}

/// [`view_use`] of a `Stmt::Use`.
// Cost: as [`view_use`].
pub(super) fn view_use_stmt(names: &NameScope, stmt: &Stmt) -> Result<RakuAstNode, ParseFailure> {
    let Stmt::Use {
        module,
        arg,
        tags,
        condition,
        if_imports,
        imports,
        site: _,
    } = stmt
    else {
        return Err(super::view::unsupported("use statement"));
    };
    view_use(
        names,
        module,
        arg.as_ref(),
        tags,
        condition.as_deref(),
        (if_imports, imports),
    )
}

/// An inline `proto sub` is the `use` argument itself in Rakudo's tree. The
/// parser declares it ahead of the import in a transparent synthetic block;
/// replace that block with the public `Statement::Use` shape.
// Cost: O(a), a = direct import arguments.
pub(super) fn view_inline_proto(
    names: &NameScope,
    proto: &Stmt,
    use_stmt: &Stmt,
) -> Result<RakuAstNode, ParseFailure> {
    let Stmt::ProtoDecl { name, .. } = proto else {
        return Err(super::view::unsupported("inline proto argument"));
    };
    let Stmt::Use {
        module,
        arg,
        tags,
        condition,
        if_imports,
        imports,
        site: _,
    } = use_stmt
    else {
        return Err(super::view::unsupported("inline proto use statement"));
    };
    let mut node = view_use(
        names,
        module,
        arg.as_ref(),
        tags,
        condition.as_deref(),
        (if_imports, imports),
    )?;
    let declaration = super::view::view_stmt(names, proto)?
        .ok_or_else(|| super::view::unsupported("inline proto declaration"))?;
    let proto_node = named_child(&declaration, "expression")?.clone();
    let argument = node
        .fields
        .iter_mut()
        .find(|f| f.name == Some("argument"))
        .ok_or_else(|| super::view::unsupported("inline proto without argument"))?;
    let RakuAstFieldValue::Node(value) = &mut argument.value else {
        return Err(super::view::unsupported("inline proto argument"));
    };
    let ItemView::RakuAst(arg_node) = value.view() else {
        return Err(super::view::unsupported("inline proto argument"));
    };
    let mut arg_node = arg_node.clone();
    if !replace_code_var(&mut arg_node, &name.resolve(), proto_node) {
        return Err(super::view::unsupported("inline proto code argument"));
    }
    *value = Item::rakuast(Box::new(arg_node));
    Ok(node)
}

fn replace_code_var(arg: &mut RakuAstNode, name: &str, proto: RakuAstNode) -> bool {
    let expected = format!("&{name}");
    let matches_var = |node: &RakuAstNode| {
        node.class == RakuAstClass::VarLexical
            && positional_leaf(node).ok().is_some_and(
                |value| matches!(value.view(), ItemView::Str(text) if text == expected),
            )
    };
    if matches_var(arg) {
        *arg = proto;
        return true;
    }
    if arg.class == RakuAstClass::ApplyListInfix
        && let Some(RakuAstField {
            value: RakuAstFieldValue::List(operands),
            ..
        }) = arg.fields.iter_mut().find(|f| f.name == Some("operands"))
    {
        for operand in operands {
            if let ItemView::RakuAst(candidate) = operand.view()
                && matches_var(candidate)
            {
                *operand = Item::rakuast(Box::new(proto));
                return true;
            }
        }
    }
    false
}

// Cost: O(1).
pub(super) fn is_source_field(field: &RakuAstField) -> bool {
    matches!(
        field.name,
        Some("source-if-condition" | "source-if-imports" | SOURCE_IMPORTS)
    )
}

/// The hidden field of a `Statement::Use` that lists the routine names the
/// parse-time scan imported into the enclosing scope.
pub(super) const SOURCE_IMPORTS: &str = "source-imports";

/// The routine names (sigil-less) a `Statement::Use` view recorded as imported
/// into its scope: empty for a hand-built node.
// Cost: O(i), i = recorded imports.
pub(super) fn recorded_imports(node: &RakuAstNode) -> Vec<String> {
    node.fields
        .iter()
        .find(|field| field.name == Some(SOURCE_IMPORTS))
        .map(|field| match &field.value {
            RakuAstFieldValue::List(items) => items
                .iter()
                .filter_map(|value| match value.view() {
                    ItemView::Str(name) => Some(name.to_string()),
                    _ => None,
                })
                .collect(),
            _ => Vec::new(),
        })
        .unwrap_or_default()
}

// Cost: O(i), i = imported names recorded by the `if` adverb.
fn lower_source_if(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<(Option<Expr>, Vec<String>), ParseFailure> {
    let condition = node
        .fields
        .iter()
        .find(|field| field.name == Some("source-if-condition"))
        .map(|_| named_child(node, "source-if-condition").and_then(|node| lower_expr(names, node)))
        .transpose()?;
    let imports = match node
        .fields
        .iter()
        .find(|f| f.name == Some("source-if-imports"))
    {
        None => Vec::new(),
        Some(_) => list_field(node, "source-if-imports")?
            .iter()
            .map(|value| match value.view() {
                ItemView::Str(name) => Ok(name.to_string()),
                _ => Err(super::lower::unsupported(node)),
            })
            .collect::<Result<Vec<_>, _>>()?,
    };
    if condition.is_none() && !imports.is_empty() {
        return Err(super::lower::unsupported(node));
    }
    Ok((condition, imports))
}

/// `need MODULE;` -> `Statement::Need(module-names => (Name,))`.
pub(super) fn view_need(module: &str) -> RakuAstNode {
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::StatementNeed,
        fields: vec![RakuAstField {
            name: Some("module-names"),
            value: RakuAstFieldValue::List(vec![Item::rakuast(Box::new(name_from_identifier(
                module,
            )))]),
        }],
    }
}

/// A statically named `require` keeps its package target through the round trip.
// Cost: O(1).
pub(super) fn view_require(
    names: &NameScope,
    args: &[Expr],
) -> Result<Option<RakuAstNode>, ParseFailure> {
    let Some((first, rest)) = args.split_first() else {
        return Ok(None);
    };
    // `Foo` / `::($name)` name the module; any other operand is the `file`.
    let target = match first {
        Expr::Literal(target) => match target.view() {
            crate::ast::LitView::Package(module) => Some(name_from_identifier(&module.resolve())),
            _ => None,
        },
        Expr::IndirectTypeLookup(inner) => {
            Some(super::symbolic_deref::indirect_name(names, inner)?)
        }
        _ => None,
    };
    let mut node = RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::StatementRequire,
        fields: vec![match target {
            Some(name) => node_field(Some("module-name"), name),
            None => node_field(Some("file"), view_expr(names, first)?),
        }],
    };
    match rest {
        [] => {}
        [import_list] => node
            .fields
            .push(node_field(Some("argument"), view_expr(names, import_list)?)),
        _ => return Ok(None),
    }
    Ok(Some(node))
}

/// Lower `Statement::Require` to the parser's package-valued call operand.
// Cost: O(1).
pub(super) fn lower_require(names: &NameScope, node: &RakuAstNode) -> Result<Expr, ParseFailure> {
    // `file` form: the operand is any expression (`require "x.pm6"`, `require $f`).
    // Otherwise `module-name`: a static name or a dynamic `::(EXPR)` lookup.
    let first = if let Ok(file) = named_child(node, "file") {
        super::lower::lower_expr(names, file)?
    } else {
        match name_parts::name_shape(named_child(node, "module-name")?) {
            Some(NameShape::Identifier(name)) => {
                Expr::Literal(crate::ast::Literal::package(Symbol::intern(&name)))
            }
            Some(NameShape::Indirect {
                expr,
                tail,
                trailing: false,
            }) if tail.is_empty() => {
                Expr::IndirectTypeLookup(Box::new(super::lower::lower_expr(names, expr)?))
            }
            _ => return Err(super::lower::unsupported(node)),
        }
    };
    let mut args = vec![first];
    if let Ok(import_list) = named_child(node, "argument") {
        args.push(lower_expr(names, import_list)?);
    }
    Ok(Expr::Call {
        name: Symbol::intern("require"),
        args,
        listop: false,
    })
}

/// `import MODULE [:TAG...];` -> `Statement::Import`, its tags as the `use`
/// statement's `argument`.
pub(super) fn view_import(
    names: &NameScope,
    module: &str,
    tags: &[String],
    arg: Option<&Expr>,
) -> Result<RakuAstNode, ParseFailure> {
    let mut node = RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::StatementImport,
        fields: vec![node_field(
            Some("module-name"),
            name_from_identifier(module),
        )],
    };
    if let Some(argument) = use_argument(names, arg, tags)? {
        node.fields.push(node_field(Some("argument"), argument));
    }
    Ok(node)
}

/// `no PRAGMA` -> `Pragma(off => True, name => PRAGMA)`.
pub(super) fn view_no(module: &str) -> RakuAstNode {
    let mut node = pragma_node(module);
    node.fields.insert(0, leaf_field(Some("off"), Item::TRUE));
    node
}

fn pragma_node(name: &str) -> RakuAstNode {
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::Pragma,
        fields: vec![leaf_field(Some("name"), Item::str(name.to_string()))],
    }
}

/// `Foo:from<NQP>` as a `Name` with a `from` colonpair, measured on 2026.09:
/// `Name.from-identifier("Foo", colonpairs => (ColonPair::Value(key => "from",
/// value => QuotedString<words val>)))`.
// Cost: O(n), n = length of the module and language names.
fn name_with_from(module: &str, language: &str) -> RakuAstNode {
    let mut name = name_from_identifier(module);
    name.fields.push(RakuAstField {
        name: Some("colonpairs"),
        value: RakuAstFieldValue::List(vec![Item::rakuast(Box::new(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::ColonPairValue,
            fields: vec![
                leaf_field(Some("key"), Item::str("from".to_string())),
                node_field(Some("value"), super::view::word_quote(language)),
            ],
        }))]),
    });
    name
}

/// The language of a module name's `from` colonpair (the inverse of
/// [`name_with_from`]).
// Cost: O(1).
fn from_language(name: &RakuAstNode) -> Option<String> {
    let field = name.fields.iter().find(|f| f.name == Some("colonpairs"))?;
    let RakuAstFieldValue::List(pairs) = &field.value else {
        return None;
    };
    let [pair] = pairs.as_slice() else {
        return None;
    };
    let ItemView::RakuAst(pair) = pair.view() else {
        return None;
    };
    if pair.class != RakuAstClass::ColonPairValue || leaf_str(pair, "key").ok()? != "from" {
        return None;
    }
    let ItemView::RakuAst(value) = pair
        .fields
        .iter()
        .find(|f| f.name == Some("value"))
        .and_then(|f| match &f.value {
            RakuAstFieldValue::Node(v) => Some(v),
            _ => None,
        })?
        .view()
    else {
        return None;
    };
    name_parts::quoted_text(value)
}

/// The `argument` of a `use` statement. Both an argument and tags at once
/// (`use Foo :tag<x>`) is a shape the parser does not keep distinct.
fn use_argument(
    names: &NameScope,
    arg: Option<&Expr>,
    tags: &[String],
) -> Result<Option<RakuAstNode>, ParseFailure> {
    match (arg, tags) {
        (None, []) => Ok(None),
        (Some(arg), []) => Ok(Some(view_expr(names, arg)?)),
        (None, tags) => Ok(tag_argument(tags)),
        (Some(_), _) => Err(super::view::unsupported(
            "use with both an argument and import tags",
        )),
    }
}

/// Import tags as one `argument`: a `ColonPair::True` for one tag, a comma
/// list of them for several, nothing for none.
fn tag_argument(tags: &[String]) -> Option<RakuAstNode> {
    match tags {
        [] => None,
        [tag] => Some(colonpair_true(tag)),
        tags => Some(RakuAstNode {
            origin: Default::default(),
            class: RakuAstClass::ApplyListInfix,
            fields: vec![
                node_field(Some("infix"), plain_infix(",")),
                RakuAstField {
                    name: Some("operands"),
                    value: RakuAstFieldValue::List(
                        tags.iter()
                            .map(|tag| Item::rakuast(Box::new(colonpair_true(tag))))
                            .collect(),
                    ),
                },
            ],
        }),
    }
}

fn colonpair_true(tag: &str) -> RakuAstNode {
    RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::ColonPairTrue,
        fields: vec![leaf_field(None, Item::str(tag.to_string()))],
    }
}

/// The pragmas whose argument is a type smiley (`use variables :D`).
// Cost: O(1).
fn is_smiley_pragma(name: &str) -> bool {
    matches!(name, "variables" | "attributes" | "parameters" | "invocant")
}

/// `RakuAST::Pragma` -> `Stmt::Use`, or `Stmt::No` when it is switched off.
pub(super) fn lower_pragma(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let module = leaf_str(node, "name")?;
    let off = node.fields.iter().any(|f| {
        f.name == Some("off") && matches!(&f.value, RakuAstFieldValue::Node(v) if v.truthy())
    });
    let (mut arg, mut tags) = lower_argument(names, node)?;
    // `Foo:from<NQP>`: the parser keeps the language as an argument and a tag.
    if let Some(language) = node
        .fields
        .iter()
        .any(|f| f.name == Some("module-name"))
        .then(|| named_child(node, "module-name"))
        .transpose()?
        .and_then(from_language)
    {
        if arg.is_some() || !tags.is_empty() {
            return Err(super::lower::unsupported(node));
        }
        arg = Some(Expr::Literal(crate::ast::Literal::str(language)));
        tags.push("from".to_string());
    }
    let (condition, if_imports) = lower_source_if(names, node)?;
    // `use variables :D`: the parser's `":D"` argument, not an import tag.
    if is_smiley_pragma(&module) {
        let [smiley] = tags.as_slice() else {
            return Err(super::lower::unsupported(node));
        };
        if off || arg.is_some() || !matches!(smiley.as_str(), "D" | "U" | "_") {
            return Err(super::lower::unsupported(node));
        }
        arg = Some(Expr::Literal(crate::ast::Literal::str(format!(
            ":{smiley}"
        ))));
        tags.clear();
    }
    if off {
        if arg.is_some() || !tags.is_empty() || condition.is_some() || !if_imports.is_empty() {
            return Err(super::lower::unsupported(node));
        }
        return Ok(Stmt::No { module, arg: None });
    }
    Ok(Stmt::Use {
        module,
        arg,
        tags,
        condition: condition.map(Box::new),
        if_imports,
        imports: recorded_imports(node),
        site: 0,
    })
}

/// `RakuAST::Statement::Use` -> `Stmt::Use`.
pub(super) fn lower_use(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let mut node = node.clone();
    let inline_proto = take_inline_proto(names, &mut node)?;
    let node = &node;
    let module = match name_parts::name_shape(named_child(node, "module-name")?) {
        Some(NameShape::Identifier(name)) => name,
        _ => return Err(super::lower::unsupported(node)),
    };
    let (mut arg, mut tags) = lower_argument(names, node)?;
    // `Foo:from<NQP>`: the parser keeps the language as an argument and a
    // tag, or beside an argument as a `from<LANG>` tag.
    if let Some(language) = from_language(named_child(node, "module-name")?) {
        if !tags.is_empty() {
            return Err(super::lower::unsupported(node));
        }
        tags.push("from".to_string());
        if arg.is_some() {
            tags.push(format!("from<{language}>"));
        } else {
            arg = Some(Expr::Literal(crate::ast::Literal::str(language)));
        }
    }
    let (condition, if_imports) = lower_source_if(names, node)?;
    // `use newline :crlf` keeps its pair as the argument, where any other
    // module's `:tag` is an import tag.
    if module == "newline"
        && arg.is_none()
        && let [tag] = tags.as_slice()
    {
        arg = Some(Expr::Binary {
            left: Box::new(Expr::Literal(crate::ast::Literal::str(tag.clone()))),
            op: crate::token_kind::TokenKind::FatArrow,
            right: Box::new(Expr::Literal(crate::ast::Literal::TRUE)),
            form: crate::ast::BinaryForm::ColonPairTrue,
        });
        tags.clear();
    }
    let use_stmt = Stmt::Use {
        module,
        arg,
        tags,
        condition: condition.map(Box::new),
        if_imports,
        imports: recorded_imports(node),
        site: 0,
    };
    Ok(match inline_proto {
        Some(proto) => super::lower_parsed_stmt(
            names,
            crate::ast::parsed::ParsedStmt::InlineProtoUse {
                proto: Box::new(proto),
                use_stmt: Box::new(use_stmt),
            },
        )?,
        None => use_stmt,
    })
}

fn take_inline_proto(
    names: &NameScope,
    node: &mut RakuAstNode,
) -> Result<Option<Stmt>, ParseFailure> {
    let Some(field) = node.fields.iter_mut().find(|f| f.name == Some("argument")) else {
        return Ok(None);
    };
    let RakuAstFieldValue::Node(value) = &mut field.value else {
        return Err(super::lower::unsupported(node));
    };
    let ItemView::RakuAst(argument) = value.view() else {
        return Err(super::lower::unsupported(node));
    };
    let mut argument = argument.clone();
    let proto = take_proto_operand(names, &mut argument)?;
    if proto.is_some() {
        *value = Item::rakuast(Box::new(argument));
    }
    Ok(proto)
}

fn take_proto_operand(
    names: &NameScope,
    argument: &mut RakuAstNode,
) -> Result<Option<Stmt>, ParseFailure> {
    let is_proto =
        |node: &RakuAstNode| node.class == RakuAstClass::Sub && super::proto::is_proto(node);
    if is_proto(argument) {
        let proto = super::proto::lower(names, argument)?;
        let Stmt::ProtoDecl { name, .. } = &proto else {
            unreachable!("proto lowerer")
        };
        *argument = super::view::var_lexical("&", &name.resolve());
        return Ok(Some(proto));
    }
    if argument.class == RakuAstClass::ApplyListInfix
        && let Some(RakuAstField {
            value: RakuAstFieldValue::List(operands),
            ..
        }) = argument
            .fields
            .iter_mut()
            .find(|f| f.name == Some("operands"))
    {
        for operand in operands {
            if let ItemView::RakuAst(candidate) = operand.view()
                && is_proto(candidate)
            {
                let proto = super::proto::lower(names, candidate)?;
                let Stmt::ProtoDecl { name, .. } = &proto else {
                    unreachable!("proto lowerer")
                };
                *operand = Item::rakuast(Box::new(super::view::var_lexical("&", &name.resolve())));
                return Ok(Some(proto));
            }
        }
    }
    Ok(None)
}

/// `RakuAST::Statement::Need` -> `Stmt::Need`. Only the one-module form the
/// view renders; several names or a version colonpair stay the boundary.
pub(super) fn lower_need(node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let names = list_field(node, "module-names")?;
    let [only] = names else {
        return Err(super::lower::unsupported(node));
    };
    let ItemView::RakuAst(name) = only.view() else {
        return Err(super::lower::unsupported(node));
    };
    match name_parts::name_shape(name) {
        Some(NameShape::Identifier(module)) => Ok(Stmt::Need { module }),
        _ => Err(super::lower::unsupported(node)),
    }
}

/// `RakuAST::Statement::Import` -> `Stmt::Import`.
pub(super) fn lower_import(names: &NameScope, node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let module = match name_parts::name_shape(named_child(node, "module-name")?) {
        Some(NameShape::Identifier(name)) => name,
        _ => return Err(super::lower::unsupported(node)),
    };
    let (arg, tags) = lower_argument(names, node)?;
    Ok(Stmt::Import { module, tags, arg })
}

/// `RakuAST::Statement::LanguageVersion` -> the parser's `use v6` form.
pub(super) fn lower_language_version(node: &RakuAstNode) -> Result<Stmt, ParseFailure> {
    let version = positional_leaf(node)?;
    if !matches!(version.view(), ItemView::Version { .. }) {
        return Err(super::lower::unsupported(node));
    }
    Ok(Stmt::LanguageVersion {
        version: version.to_string_value(),
    })
}

/// Split a `use` statement's `argument` back into the parser's argument and
/// import tags: a `ColonPair::True`, or a comma list made only of them, is a
/// tag list; anything else is the argument.
fn lower_argument(
    names: &NameScope,
    node: &RakuAstNode,
) -> Result<(Option<Expr>, Vec<String>), ParseFailure> {
    let Ok(argument) = named_child(node, "argument") else {
        return Ok((None, Vec::new()));
    };
    if let Some(tag) = colonpair_true_key(argument) {
        return Ok((None, vec![tag]));
    }
    if argument.class == RakuAstClass::ApplyListInfix
        && let Ok(operands) = list_field(argument, "operands")
        && !operands.is_empty()
    {
        let tags = operands
            .iter()
            .map(|operand| match operand.view() {
                ItemView::RakuAst(operand) => colonpair_true_key(operand),
                _ => None,
            })
            .collect::<Option<Vec<_>>>();
        if let Some(tags) = tags {
            return Ok((None, tags));
        }
    }
    let lowered = lower_expr(names, argument)?;
    // The parser keeps the parentheses of an import list (`use Foo ()`, `use Foo
    // (1, 2)`); an empty one is what suppresses the module's default exports.
    let lowered = if argument.class == RakuAstClass::CircumfixParentheses
        && !matches!(lowered, Expr::Grouped(_))
    {
        Expr::Grouped(Box::new(lowered))
    } else {
        lowered
    };
    Ok((Some(lowered), Vec::new()))
}

fn colonpair_true_key(node: &RakuAstNode) -> Option<String> {
    if node.class != RakuAstClass::ColonPairTrue {
        return None;
    }
    match positional_leaf(node).ok()?.view() {
        ItemView::Str(key) => Some(key.to_string()),
        _ => None,
    }
}

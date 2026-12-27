//! [`resolve`]: hand the recorded comments to the declarations they
//! document, and name each documented declaration by the structure the parse
//! recorded (see the parent module's docs for the rules).

use std::collections::{BTreeMap, HashMap};

use super::{Comment, Site, SiteIdent, Table};
use crate::decl_doc::{DeclDoc, DocComment, DocDeclKind, DocParam};

/// The innermost site of `sites` enclosing offset `at` that `pick` accepts.
fn enclosing(
    sites: &BTreeMap<usize, Site>,
    at: usize,
    pick: impl Fn(&SiteIdent) -> bool,
) -> Option<(usize, &Site)> {
    sites
        .range(..at)
        .rev()
        .find(|(_, site)| at < site.end && pick(&site.ident))
        .map(|(s, site)| (*s, site))
}

/// Whether offset `at`, after the start of `site`, is in the text of an enum
/// or a subset. Either is declared at its end, so a `#=` before that does not
/// document it.
// Cost: O(1).
fn in_undeclared_type(site: &Site, at: usize) -> bool {
    matches!(
        site.ident,
        SiteIdent::Package {
            container: false,
            ..
        }
    ) && site.lines.hold(at)
}

/// The declaration a leading `#|` at `at` documents: the next one to start,
/// or the enum or subset around the comment when none starts inside it.
// Cost: O(s), s = declarations before the comment.
fn leading_owner(t: &Table, at: usize, comment: &Comment) -> Option<usize> {
    let mut following = t.sites.range(comment.next_token..).peekable();
    let mut next = None;
    while let Some((&start, site)) = following.next() {
        next = Some(start);
        // A constant is declared behind its value.
        let declared_in_value = matches!(site.ident, SiteIdent::Variable { behind: true, .. })
            && following
                .peek()
                .is_some_and(|(inner, _)| **inner < site.lines.text_end());
        if !declared_in_value {
            break;
        }
    }
    let around = t
        .sites
        .range(..at)
        .rev()
        .find(|(_, site)| in_undeclared_type(site, at));
    match around {
        Some((owner, site)) if !next.is_some_and(|next| site.lines.hold(next)) => Some(*owner),
        _ => next,
    }
}

/// Where `site`, which starts at `start`, last became the declaration a `#=`
/// at `at` documents: where it is declared, or past its text when it is
/// declared again at its end.
// Cost: O(log v), v = variables with a `where` clause.
fn declared_at(t: &Table, start: usize, site: &Site, at: usize) -> usize {
    if let Some(&behind_clause) = t.constrained.get(&start) {
        return behind_clause;
    }
    let again = match &site.ident {
        SiteIdent::Attr { initialized, .. } | SiteIdent::Variable { initialized, .. } => {
            !initialized
        }
        SiteIdent::Param(_) => false,
        SiteIdent::Package { .. }
        | SiteIdent::Routine { .. }
        | SiteIdent::GrammarRule { .. }
        | SiteIdent::Anon { .. } => true,
    };
    let end = site.lines.text_end();
    if again && end <= at { end } else { start }
}

fn is_block(site: &Site) -> bool {
    matches!(site.ident, SiteIdent::Anon { block: true, .. })
}

/// The routine or block the parameter at `at` belongs to.
// Cost: O(s), s = declarations before the parameter.
fn owner_of_params(sites: &BTreeMap<usize, Site>, at: usize) -> Option<(usize, &Site)> {
    enclosing(sites, at, |ident| {
        matches!(
            ident,
            SiteIdent::Routine { .. } | SiteIdent::Anon { .. } | SiteIdent::GrammarRule { .. }
        )
    })
}

/// The block declared last before `at` that a `#=` starting on `line` there is
/// next to, by [`super::lines`]' rule, and where it was declared.
// Cost: O(s), s = declarations before the comment.
fn block_owner(
    t: &Table,
    at: usize,
    line: i64,
    last_line: &HashMap<usize, i64>,
) -> Option<(usize, usize)> {
    t.sites
        .range(..at)
        .filter(|(_, site)| is_block(site))
        .filter(|(start, site)| {
            site.lines
                .base_line(at)
                .is_some_and(|base| line <= last_line.get(start).map_or(base, |&l| l.max(base)) + 1)
        })
        .map(|(&start, site)| (declared_at(t, start, site, at), start))
        .max()
}

/// The declaration a trailing `#=` at `at` documents, if any: the one that
/// started last before it among those whose extent (or the whitespace after
/// it) it lies in, an enum or subset not declared yet left out (a subset is
/// declared where its condition starts), provided rakudo's line rule
/// ([`super::lines`]) still lets it reach that far. `last_line` holds, per declaration, the start line of
/// the last `#=` it took.
fn trailing_owner(
    t: &Table,
    at: usize,
    comment: &Comment,
    last_line: &mut HashMap<usize, i64>,
) -> Option<usize> {
    let around = t.sites.range(..at).rev().find(|(start, site)| {
        let declared =
            !in_undeclared_type(site, at) || t.conditions.range(**start..=at).next().is_some();
        at < site.claim_end && !is_block(site) && declared
    });
    // `constant c = sub { }; #= x`: the constant is declared last.
    let behind = t.sites.range(..at).rev().find(|(_, site)| {
        matches!(site.ident, SiteIdent::Variable { behind: true, .. })
            && at < site.claim_end
            && site.lines.text_end() <= at
    });
    let around = behind.or(around);
    let declared = around.map(|(&start, site)| declared_at(t, start, site, at));
    let block = block_owner(t, at, comment.line, last_line)
        .filter(|(block_declared, _)| declared.is_none_or(|declared| declared < *block_declared));
    if let Some((_, block)) = block {
        last_line.insert(block, comment.line);
        return Some(block);
    }
    let (owner, site) = around?;
    // One in the sub-signature of a routine's parameter documents the routine.
    if matches!(&site.ident, SiteIdent::Param(param) if param.nested)
        && let Some((routine, _)) =
            owner_of_params(&t.sites, *owner).filter(|(_, owner)| !is_block(owner))
    {
        return Some(routine);
    }
    if let Some(base) = site.lines.base_line(at) {
        let anchor = last_line.get(owner).map_or(base, |&l| l.max(base));
        if comment.line > anchor + 1 {
            return None;
        }
        last_line.insert(*owner, comment.line);
    }
    Some(*owner)
}

/// Forget the blocks written in the text of an enum or a subset
/// (`where { ... }`): the type is declared after them, so they take no comment.
// Cost: O(s * t), s = declarations, t = enums and subsets around one.
pub(super) fn drop_blocks_of_types(sites: &mut BTreeMap<usize, Site>) {
    let types: Vec<(usize, usize)> = sites
        .iter()
        .filter(|(_, site)| {
            matches!(
                site.ident,
                SiteIdent::Package {
                    container: false,
                    ..
                }
            )
        })
        .map(|(&start, site)| (start, site.lines.text_end()))
        .collect();
    for (start, end) in types {
        let inside: Vec<usize> = sites
            .range(start..end)
            .filter(|(_, site)| is_block(site))
            .map(|(&at, _)| at)
            .collect();
        for at in inside {
            sites.remove(&at);
        }
    }
}

/// Hand every comment to the declaration it documents (see the module docs).
/// A comment that documents nothing gets rakudo's "Missing declarand" worry,
/// a trailing one reported on the line it ends on -- in the program's own
/// units only, see `set_parser_module_unit`.
fn assign_comments(t: &Table) -> HashMap<usize, DeclDoc> {
    let mut leading: HashMap<usize, Vec<&Comment>> = HashMap::new();
    let mut trailing: HashMap<usize, Vec<&Comment>> = HashMap::new();
    // Where each owner's comments start and end.
    let mut spans: HashMap<usize, (usize, usize)> = HashMap::new();
    let mut last_line: HashMap<usize, i64> = HashMap::new();
    // Rakudo reports the leading comments no declaration follows once, at the
    // head of the unit.
    if !crate::parser::stmt::simple::parser_module_unit()
        && t.comments
            .iter()
            .any(|(&at, comment)| !comment.trailing && leading_owner(t, at, comment).is_none())
    {
        crate::parser::add_parse_worry(
            "Missing declarand for leading declarator doc".to_string(),
            1,
            crate::parser::primary::span_text::here_pointer(0),
        );
    }
    for (&at, comment) in &t.comments {
        let owner = if comment.trailing {
            let owner = trailing_owner(t, at, comment, &mut last_line);
            if owner.is_none() && !crate::parser::stmt::simple::parser_module_unit() {
                let end = u32::try_from(comment.end).unwrap_or(u32::MAX);
                crate::parser::add_parse_worry(
                    "Missing declarand for trailing declarator doc".to_string(),
                    comment.end_line,
                    crate::parser::primary::span_text::here_pointer(end),
                );
            }
            owner
        } else {
            leading_owner(t, at, comment)
        };
        if let Some(owner) = owner {
            let texts = if comment.trailing {
                &mut trailing
            } else {
                &mut leading
            };
            texts.entry(owner).or_default().push(comment);
            let span = spans.entry(owner).or_insert((at, comment.end));
            *span = (span.0.min(at), span.1.max(comment.end));
        }
    }
    let mut docs: HashMap<usize, DeclDoc> = HashMap::new();
    // The joined text is what `.WHY` answers; the lines are the comments as
    // written, which RakuAST keeps.
    let join = |comments: &[&Comment]| {
        comments
            .iter()
            .map(|c| c.text.as_str())
            .collect::<Vec<_>>()
            .join(" ")
    };
    let raws = |comments: &[&Comment]| comments.iter().map(|c| c.raw.clone()).collect();
    for (owner, comments) in leading {
        let doc = docs.entry(owner).or_default();
        doc.leading = Some(join(&comments));
        doc.leading_lines = raws(&comments);
    }
    for (owner, comments) in trailing {
        let doc = docs.entry(owner).or_default();
        doc.trailing = Some(join(&comments));
        doc.trailing_lines = raws(&comments);
    }
    for (owner, (from, to)) in spans {
        if let (Some(doc), Ok(from), Ok(to)) =
            (docs.get_mut(&owner), u32::try_from(from), u32::try_from(to))
        {
            doc.span = Some((from, to));
        }
    }
    docs
}

/// For each type, how many types filed under the same name start before it.
// Cost: O(s), s = sites.
fn type_indices(
    sites: &BTreeMap<usize, Site>,
    qualified: &HashMap<usize, String>,
) -> HashMap<usize, usize> {
    let mut counters: HashMap<&str, usize> = HashMap::new();
    let mut indices = HashMap::new();
    for (start, site) in sites {
        if let SiteIdent::Package { name, .. } = &site.ident {
            let filed_under = qualified.get(start).unwrap_or(name);
            let counter = counters.entry(filed_under).or_insert(0);
            indices.insert(*start, *counter);
            *counter += 1;
        }
    }
    indices
}

pub(super) fn resolve(t: &Table) -> Vec<DocComment> {
    let mut docs = assign_comments(t);
    let sites = &t.sites;
    let is_container = |i: &SiteIdent| {
        matches!(
            i,
            SiteIdent::Package {
                container: true,
                ..
            }
        )
    };
    // Qualified package names, outermost first so an inner one can extend
    // its parent's.
    let mut qualified: HashMap<usize, String> = HashMap::new();
    for (&s, site) in sites {
        if let SiteIdent::Package {
            name,
            container: true,
            ..
        } = &site.ident
        {
            let parent = enclosing(sites, s, is_container).and_then(|(p, _)| qualified.get(&p));
            let full = match parent {
                Some(parent) if !name.contains("::") => format!("{parent}::{name}"),
                _ => name.clone(),
            };
            qualified.insert(s, full);
        }
    }
    let package_of =
        |s: usize| enclosing(sites, s, is_container).map(|(p, _)| qualified[&p].clone());
    let member_key = |s: usize, name: &str| match package_of(s) {
        Some(pkg) => format!("{pkg}::{name}"),
        None => name.to_string(),
    };
    // A routine's base key, before a multi candidate's `/multi.N` suffix.
    let routine_key = |s: usize, name: &str, callable: Option<&str>| match callable {
        Some(_) => member_key(s, name),
        None => format!("&{name}"),
    };
    // Candidate and role-variant indices count every declaration, documented
    // or not, in source order -- the order the runtime numbers them in.
    let mut multi_index: HashMap<usize, usize> = HashMap::new();
    let mut role_index: HashMap<usize, usize> = HashMap::new();
    let mut multi_counters: HashMap<String, usize> = HashMap::new();
    let mut role_counters: HashMap<String, usize> = HashMap::new();
    for (&s, site) in sites {
        match &site.ident {
            SiteIdent::Routine {
                name,
                callable,
                multi: true,
                ..
            } => {
                let counter = multi_counters
                    .entry(routine_key(s, name, *callable))
                    .or_insert(0);
                multi_index.insert(s, *counter);
                *counter += 1;
            }
            SiteIdent::Package { is_role: true, .. } => {
                let counter = role_counters.entry(qualified[&s].clone()).or_insert(0);
                role_index.insert(s, *counter);
                *counter += 1;
            }
            _ => {}
        }
    }
    let type_index = type_indices(sites, &qualified);
    let mut out = Vec::new();
    for (&s, site) in sites {
        let Some(doc) = docs.remove(&s) else {
            continue;
        };
        let mut entry = DocComment {
            doc,
            start: s,
            ..DocComment::default()
        };
        match &site.ident {
            SiteIdent::Package {
                name, container, ..
            } => {
                let full = if *container {
                    qualified[&s].clone()
                } else {
                    name.clone()
                };
                entry.key = match role_index.get(&s) {
                    Some(&n) if n > 0 => format!("{full}/role.{n}"),
                    _ => full.clone(),
                };
                entry.wherefore_name = full;
                entry.nth = type_index.get(&s).copied();
                entry.kind = DocDeclKind::Package;
            }
            SiteIdent::Routine {
                name,
                callable,
                proto,
                line,
                ..
            } => {
                let base = routine_key(s, name, *callable);
                entry.line = *line;
                entry.key = match multi_index.get(&s) {
                    Some(n) => format!("{base}/multi.{n}"),
                    None => base.clone(),
                };
                entry.wherefore_name = base;
                entry.kind = DocDeclKind::Sub;
                entry.is_proto = *proto;
                entry.callable_type_override = callable.map(str::to_string);
            }
            SiteIdent::GrammarRule { name, line } => {
                entry.line = *line;
                entry.key = member_key(s, name);
                entry.wherefore_name = entry.key.clone();
                entry.kind = DocDeclKind::GrammarRule;
            }
            SiteIdent::Attr { sigiled, .. } => {
                entry.nth = enclosing(sites, s, is_container)
                    .and_then(|(owner, _)| type_index.get(&owner).copied());
                entry.key = member_key(s, sigiled);
                entry.wherefore_name = entry.key.clone();
                entry.kind = DocDeclKind::Attr;
            }
            SiteIdent::Param(param) => {
                let sigiled = &param.sigiled;
                let owner = owner_of_params(sites, s).filter(|_| !param.declared);
                entry.start = param.start;
                entry.param = Some(Box::new(DocParam {
                    def: param.def.clone(),
                    in_block: owner.is_none_or(|(_, site)| {
                        is_block(site) || matches!(site.ident, SiteIdent::GrammarRule { .. })
                    }),
                }));
                entry.key = match owner.map(|(o, site)| (o, &site.ident)) {
                    Some((
                        o,
                        SiteIdent::Routine {
                            name,
                            callable,
                            line,
                            ..
                        },
                    )) => {
                        entry.line = *line;
                        format!("{}::{sigiled}", routine_key(o, name, *callable))
                    }
                    Some((o, SiteIdent::GrammarRule { name, line })) => {
                        entry.line = *line;
                        format!("{}::{sigiled}", member_key(o, name))
                    }
                    Some((o, _)) => {
                        entry.line = sites
                            .get(&o)
                            .and_then(|site| usize::try_from(site.lines.start_line()).ok())
                            .unwrap_or_default();
                        format!("&<anon>::{sigiled}")
                    }
                    None => sigiled.clone(),
                };
                entry.wherefore_name = sigiled.clone();
                entry.kind = DocDeclKind::Param;
                // A variable of a list has its value's `.WHY`, not this one.
                entry.is_anonymous = param.declared;
            }
            SiteIdent::Variable { .. } => {
                entry.kind = DocDeclKind::Variable;
            }
            SiteIdent::Anon {
                block,
                callable,
                return_type,
                slot,
            } => {
                slot.fill(entry.doc.clone());
                entry.key = if *block { "<block>" } else { "&<anon>" }.to_string();
                entry.wherefore_name = entry.key.clone();
                entry.kind = if *block {
                    DocDeclKind::Block
                } else {
                    DocDeclKind::Sub
                };
                entry.callable_type_override = callable.map(str::to_string);
                entry.return_type = return_type.clone();
                entry.is_anonymous = true;
            }
        }
        out.push(entry);
    }
    out
}

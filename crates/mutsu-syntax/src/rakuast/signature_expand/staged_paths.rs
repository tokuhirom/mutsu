//! Where each target of a declaration group reads from the staged RHS.

use crate::ast::{Expr, ParamDef, ParamTarget, SignatureDecl, SignatureGroup, SignatureVar};

/// Where one flattened target reads its value.
#[derive(Clone, Default)]
pub(super) struct Leaf {
    /// The staging array it reads.
    pub(super) array: String,
    /// Its index in each enclosing group of that array, outermost first.
    pub(super) path: Vec<usize>,
    /// It follows an `@` or `%` target that took the rest of the list.
    pub(super) exhausted: bool,
}

/// The staging array of a nested group.
pub(super) struct GroupStage {
    /// The target it is filled ahead of: the first one of the group.
    pub(super) before: usize,
    pub(super) array: String,
    pub(super) source: Expr,
}

/// The reads of a whole declaration.
pub(super) struct StagingPlan {
    pub(super) leaves: Vec<Leaf>,
    pub(super) stages: Vec<GroupStage>,
    /// The value of the declaration: what each top-level element was given.
    pub(super) values: Vec<Expr>,
}

/// The plan of `decl`, whose right side is staged in `array`.
///
/// A bind reads a nested target through its position path, so that it reaches
/// the element's own container. An assignment lists the value a nested group is
/// given in a staging array of its own, whatever that value is: `my ($a, ($b,
/// $c)) = 1, 2` leaves `$b` 2 and `$c` undefined. An empty group takes no value.
// Cost: O(n * d), n = targets and groups, d = nesting depth.
pub(super) fn staging_plan(decl: &SignatureDecl, array: &str) -> StagingPlan {
    let flat: Vec<SignatureGroup>;
    let shape = match &decl.group_shape {
        Some(shape) => shape,
        None => {
            flat = (0..decl.vars.len()).map(SignatureGroup::Var).collect();
            &flat
        }
    };
    let mut plan = StagingPlan {
        leaves: vec![Leaf::default(); decl.vars.len()],
        stages: Vec::new(),
        values: Vec::new(),
    };
    if decl.init.as_ref().is_some_and(|init| init.is_binding) {
        bound_paths(shape, array, &[], &mut plan.leaves);
    } else {
        plan.values = plan.assign(shape, decl.params.as_deref(), &decl.vars, array);
    }
    plan
}

/// The position path of each target of a bind.
// Cost: O(n * d), n = targets and groups, d = nesting depth.
fn bound_paths(members: &[SignatureGroup], array: &str, prefix: &[usize], leaves: &mut [Leaf]) {
    for (position, member) in members.iter().enumerate() {
        let mut path = prefix.to_vec();
        path.push(position);
        if let SignatureGroup::Var(index) | SignatureGroup::Destructured(index, _) = member {
            leaves[*index] = Leaf {
                array: array.to_string(),
                path: path.clone(),
                exhausted: false,
            };
        }
        if let SignatureGroup::Group(inner)
        | SignatureGroup::Array(inner)
        | SignatureGroup::Destructured(_, inner) = member
        {
            bound_paths(inner, array, &path, leaves);
        }
    }
}

impl StagingPlan {
    /// Plan the assignment of the list in `array` to `members`, written as
    /// `params`. Answers the value each of them was given. A bare `::T` is
    /// no container and takes none (#25198).
    // Cost: O(n), n = targets and groups.
    fn assign(
        &mut self,
        members: &[SignatureGroup],
        params: Option<&[ParamDef]>,
        vars: &[SignatureVar],
        array: &str,
    ) -> Vec<Expr> {
        let mut values = Vec::with_capacity(members.len());
        let mut exhausted = false;
        for (at, member) in members.iter().enumerate() {
            let param = params.and_then(|params| params.get(at));
            if param.is_some_and(|param| param.target == ParamTarget::TypeCapture) {
                continue;
            }
            let position = values.len();
            let (value, nested) = match member {
                SignatureGroup::Var(index) | SignatureGroup::Destructured(index, _) => {
                    let var = &vars[*index];
                    self.leaves[*index] = Leaf {
                        array: array.to_string(),
                        path: vec![position],
                        exhausted,
                    };
                    exhausted |= var.is_slurpy || var.name.starts_with(['@', '%']);
                    let value = if var.literal_value.is_some() {
                        staged_element(array, &[position])
                    } else if var.sigilless {
                        Expr::BareWord(var.name.clone())
                    } else {
                        crate::ast::signature_decl::declared_var_read(&var.name)
                    };
                    let nested = match member {
                        SignatureGroup::Destructured(_, inner) => Some((inner, value.clone())),
                        _ => None,
                    };
                    (value, nested)
                }
                SignatureGroup::Group(inner) | SignatureGroup::Array(inner) => {
                    if member.first_var().is_none() {
                        continue;
                    }
                    if exhausted {
                        let source = Expr::BareWord("Any".to_string());
                        (
                            Expr::Literal(crate::ast::Literal::NIL),
                            Some((inner, source)),
                        )
                    } else {
                        let read = staged_element(array, &[position]);
                        let value = Expr::Ternary {
                            cond: Box::new(super::staged_exists(
                                Expr::ArrayVar(array.to_string()),
                                position,
                            )),
                            then_expr: Box::new(itemized(read.clone())),
                            else_expr: Box::new(Expr::Literal(crate::ast::Literal::NIL)),
                        };
                        (value, Some((inner, read)))
                    }
                }
            };
            values.push(value);
            if let Some((inner, source)) = nested
                && let Some(before) = inner.iter().find_map(SignatureGroup::first_var)
            {
                let stage = format!("__destructure_tmp__{}", self.stages.len() + 1);
                self.stages.push(GroupStage {
                    before,
                    array: stage.clone(),
                    source,
                });
                let nested = param.and_then(|param| param.sub_signature.as_deref());
                self.assign(inner, nested, vars, &stage);
            }
        }
        values
    }
}

/// `EXPR.item`: a nested group sits in a container of the assigned list.
// Cost: O(1).
fn itemized(expr: Expr) -> Expr {
    Expr::MethodCall {
        target: Box::new(expr),
        name: crate::symbol::Symbol::intern("item"),
        args: Vec::new(),
        modifier: None,
        quoted: false,
        sugar: false,
    }
}

/// The staged list, or the nested element of it that `parent` names.
// Cost: O(d), d = nesting depth.
pub(super) fn staged_container(array_bare: &str, parent: &[usize]) -> Expr {
    parent
        .iter()
        .fold(Expr::ArrayVar(array_bare.to_string()), |target, &at| {
            Expr::Index {
                target: Box::new(target),
                index: Box::new(Expr::Literal(crate::ast::Literal::int(at as i64))),
                is_positional: true,
                spelling: Default::default(),
            }
        })
}

/// The staged RHS element a target at `path` reads.
// Cost: O(d), d = nesting depth.
pub(super) fn staged_element(array_bare: &str, path: &[usize]) -> Expr {
    let Some((position, parent)) = path.split_last() else {
        return Expr::Literal(crate::ast::Literal::NIL);
    };
    Expr::Index {
        target: Box::new(staged_container(array_bare, parent)),
        index: Box::new(Expr::Literal(crate::ast::Literal::int(*position as i64))),
        is_positional: true,
        spelling: Default::default(),
    }
}

use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    /// Dispatch enum type-object pick/roll methods.
    pub(super) fn dispatch_enum_pick_roll(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !matches!(method, "pick" | "roll") || args.len() > 1 {
            return None;
        }
        let enum_type_name: Option<String> = match target.view() {
            ValueView::Package(type_name) => Some(type_name.resolve()),
            ValueView::Str(type_name)
                if self.types.registry().enum_types.contains_key(type_name.as_str()) =>
            {
                Some(type_name.to_string())
            }
            ValueView::Mixin(_, mixins) => mixins.values().find_map(|v| match v.view() {
                ValueView::Enum { enum_type, .. }
                    if self
                        .types.registry()
                        .enum_types
                        .contains_key(enum_type.as_str()) =>
                {
                    Some(enum_type.resolve())
                }
                _ => None,
            }),
            _ => None,
        };
        let type_name = enum_type_name?;
        let pool: Option<Vec<Value>> = if type_name == "Bool" {
            Some(vec![Value::FALSE, Value::TRUE])
        } else {
            self.types.registry().enum_types.get(&type_name).map(|variants| {
                variants
                    .iter()
                    .enumerate()
                    .map(|(index, (key, value))| {
                        Value::enum_parts(
                            Symbol::intern(&type_name),
                            Symbol::intern(key),
                            value.clone(),
                            index,
                        )
                    })
                    .collect()
            })
        };
        let pool = pool?;
        // `E.pick(* - 1)` calls the code with the number of values.
        if let Some(arg) = args.first()
            && arg.as_sub().is_some()
        {
            let count = crate::builtins::method_table::collections::sampling::callable_count(
                self,
                &Value::array(pool.clone()),
                arg,
                false,
            )?;
            return Some(count.and_then(|count| pick_roll_from_pool(method, &[count], pool)));
        }
        Some(pick_roll_from_pool(method, args, pool))
    }

    /// Dispatch string pick/roll (character-wise).
    pub(super) fn dispatch_string_pick_roll(
        &self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Str(s) = target.view() else {
            return None;
        };
        if !matches!(method, "pick" | "roll") || args.len() > 1 {
            return None;
        }
        let chars: Vec<Value> = s.chars().map(|c| Value::str(c.to_string())).collect();
        if chars.is_empty() {
            return Some(Ok(if args.is_empty() {
                Value::NIL
            } else {
                Value::array(Vec::new())
            }));
        }
        Some(pick_roll_from_pool(method, args, chars))
    }

}

/// Pick or roll from a pool of values.
pub(super) fn pick_roll_from_pool(
    method: &str,
    args: &[Value],
    pool: Vec<Value>,
) -> Result<Value, RuntimeError> {
    if pool.is_empty() {
        return Ok(Value::NIL);
    }
    if args.is_empty() {
        let idx =
            (crate::builtins::rng::builtin_rand() * pool.len() as f64) as usize % pool.len();
        return Ok(pool[idx].clone());
    }
    let count = match args[0].view() {
        ValueView::Int(i) if i > 0 => Some(i as usize),
        ValueView::Int(_) => Some(0),
        ValueView::Num(f) if f.is_nan() => {
            return Err(RuntimeError::cannot_convert_number(f64::NAN, "Int"));
        }
        ValueView::Num(f) if f.is_infinite() && f.is_sign_positive() => None,
        ValueView::Num(f) if f < 0.0 => Some(0),
        ValueView::Num(f) => Some(f as usize),
        ValueView::Whatever => None,
        ValueView::Str(s) => s.trim().parse::<i64>().ok().map(|n| n.max(0) as usize),
        _ => None,
    };
    let Some(count) = count else {
        if method == "pick" {
            let mut items = pool;
            let len = items.len();
            for i in (1..len).rev() {
                let j =
                    (crate::builtins::rng::builtin_rand() * (i + 1) as f64) as usize % (i + 1);
                items.swap(i, j);
            }
            return Ok(Value::array(items));
        }
        if pool.is_empty() {
            return Ok(Value::seq(Vec::new()));
        }
        // `.roll(*)` is a genuinely infinite Seq: each pull is an
        // independent random pick from `pool`. Represent it as a
        // sequence-spec lazy list (like `1...*`) instead of eagerly
        // generating a fixed-size prefix, so it renders Rakudo's `(...)`
        // gist placeholder and can be pulled indefinitely.
        return Ok(Value::lazy_list(crate::gc::Gc::new(
            crate::value::LazyList::new_sequence(
                Vec::new(),
                crate::value::SequenceSpec::RollPool(pool),
            ),
        )));
    };
    if method == "pick" {
        if count == 0 {
            return Ok(Value::array(Vec::new()));
        }
        let mut items = pool;
        let mut out = Vec::with_capacity(count.min(items.len()));
        for _ in 0..count.min(items.len()) {
            let idx = (crate::builtins::rng::builtin_rand() * items.len() as f64) as usize
                % items.len();
            out.push(items.swap_remove(idx));
        }
        return Ok(Value::array(out));
    }
    if count == 0 {
        return Ok(Value::array(Vec::new()));
    }
    if count == 1 {
        let idx =
            (crate::builtins::rng::builtin_rand() * pool.len() as f64) as usize % pool.len();
        return Ok(pool[idx].clone());
    }
    let mut out = Vec::with_capacity(count);
    for _ in 0..count {
        let idx =
            (crate::builtins::rng::builtin_rand() * pool.len() as f64) as usize % pool.len();
        out.push(pool[idx].clone());
    }
    Ok(Value::array(out))
}

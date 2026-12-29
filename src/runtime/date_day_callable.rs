//! The day of a `Date` or `DateTime` counted from the end of its month:
//! `Date.new(2024, 2, *)` is the last day, `Date.new(2024, 2, *-1)` the one
//! before. A callable day gets the number of days of the month.
//!
//! The builders of both classes read plain values only, so the day is replaced
//! in the arguments before they run.

use super::*;
use crate::builtins::methods_0arg::temporal::days_in_month;

/// Whether `day` is a `*` or code to call with the days of the month.
// Cost: O(1).
fn counts_from_end(day: &Value) -> bool {
    matches!(
        day.view(),
        ValueView::Whatever | ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
    )
}

impl Interpreter {
    /// The arguments of `Date.new` or `DateTime.new` as the builders take them:
    /// no `Proxy`, and the day a number.
    // Cost: O(a), a = arguments, plus one call of a callable day.
    pub(crate) fn date_ctor_args(
        &mut self,
        class: &str,
        args: &[Value],
    ) -> Result<Vec<Value>, RuntimeError> {
        let mut args = self.fetch_proxy_ctor_args(args)?;
        self.judge_object_of_date_ctor(class, &mut args)?;
        self.resolve_day_from_end(&mut args, (1970, 1))?;
        Ok(args)
    }

    /// The one positional of `Date.new` or `DateTime.new` when it is an object
    /// of a plain user class: no candidate takes it, whatever its `Str` or its
    /// `Numeric` answers, but `DateTime.new` takes an object that does `Real`
    /// as the number of seconds it is.
    // Cost: O(a), a = arguments; beside an object, O(d), d = MRO depth, plus
    // its `Bridge`.
    fn judge_object_of_date_ctor(
        &mut self,
        class: &str,
        args: &mut [Value],
    ) -> Result<(), RuntimeError> {
        let mut positionals = (0..args.len()).filter(|&i| !args[i].is_string_pair_value());
        let (Some(at), None) = (positionals.next(), positionals.next()) else {
            return Ok(());
        };
        let object = args[at].deref_container();
        let ValueView::Instance { class_name, .. } = object.view() else {
            return Ok(());
        };
        if !self.types.user_declared_classes.contains(class_name.as_str())
            || !self.types.is_plain_user_class(class_name.as_str())
        {
            return Ok(());
        }
        if class == "DateTime" && self.is_real_role_object(&object) {
            args[at] = self.coerce_numeric_bridge_value(object)?;
            return Ok(());
        }
        Err(super::methods_signature_errors::builtin_method_no_match(
            &Value::package(crate::symbol::Symbol::intern(class)),
            "new",
            args,
        ))
    }

    /// Replace a day of `args` that counts from the end of the month, the
    /// positional third one or `:day`, by its number. `year_month` is what
    /// `args` do not name.
    // Cost: O(a), a = arguments, plus one call of a callable day.
    pub(crate) fn resolve_day_from_end(
        &mut self,
        args: &mut [Value],
        (mut year, mut month): (i64, i64),
    ) -> Result<(), RuntimeError> {
        let mut positionals = 0;
        let mut found = None;
        for (index, arg) in args.iter().enumerate() {
            let arg = arg.deref_container();
            if let ValueView::Pair(key, value) = arg.view() {
                let value = value.deref_container();
                match key.as_str() {
                    "year" => year = to_int(&value),
                    "month" => month = to_int(&value),
                    "day" if counts_from_end(&value) => found = Some((index, value, true)),
                    _ => {}
                }
                continue;
            }
            match positionals {
                0 => year = to_int(&arg),
                1 => month = to_int(&arg),
                2 if counts_from_end(&arg) => found = Some((index, arg, false)),
                _ => {}
            }
            positionals += 1;
        }
        let Some((index, day, named)) = found else {
            return Ok(());
        };
        let day = if !(1..=12).contains(&month) {
            // The builder refuses the month before it looks at the day.
            Value::int(1)
        } else {
            let last = Value::int(days_in_month(year, month));
            if matches!(day.view(), ValueView::Whatever) {
                last
            } else {
                let day = self.call_sub_value(day, vec![last])?.deref_container();
                if !matches!(
                    day.view(),
                    ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Bool(_)
                ) {
                    return Err(self.throw_type_check_return("Int:D", &day));
                }
                day
            }
        };
        args[index] = if named {
            Value::pair("day".to_string(), day)
        } else {
            day
        };
        Ok(())
    }
}

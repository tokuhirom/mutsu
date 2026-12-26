//! A core routine that is only another way to call a method, while the method
//! is wrapped.
//!
//! Rakudo's `uc $x` is `$x.uc`, so a wrapper of the method runs for the routine
//! too. The routines here are computed without that call, and hand over to the
//! method once a program wrapped one of its name.

use super::*;
use crate::symbol::Symbol;

/// Where a routine finds the invocant of its method among its arguments.
#[derive(Clone, Copy, PartialEq)]
enum Invocant {
    /// The first argument: `substr($s, 1)`.
    First,
    /// The second argument, the first one stays an argument: `split(",", $s)`.
    Second,
    /// The arguments after the first one, a list if there are several:
    /// `map(&f, 1, 2)`.
    Rest,
    /// As `Rest`, always an `Array`: `join(",", 1, 2)`.
    RestArray,
    /// All arguments, a list if there are several: `reverse(1, 2)`.
    All,
}

/// How the routine `name` calls the method of its name, or `None` when it is no
/// such routine.
// Cost: O(|name|).
fn delegation(name: &str) -> Option<Invocant> {
    Some(match name {
        "uc" | "lc" | "tc" | "fc" | "tclc" | "wordcase" | "flip" | "chars" | "ords" | "ord"
        | "chomp" | "chop" | "trim" | "trim-leading" | "trim-trailing" | "lines" | "words"
        | "samecase" | "samemark" | "index" | "rindex" | "indices" | "substr" | "sign" | "sqrt"
        | "floor" | "ceiling" | "round" | "truncate" | "exp" | "log" | "sin" | "cos" | "tan"
        | "asin" | "acos" | "atan" | "atan2" | "sec" | "chr" | "unimatch" | "uniname"
        | "uniprop" | "unival" | "univals" | "uninames" | "is-prime" | "cis" | "lsb" | "msb"
        | "unpolar" | "elems" | "keys" | "values" | "kv" | "pairs" | "push" | "pop" | "shift"
        | "unshift" | "append" | "prepend" | "splice" | "rotate" | "combinations"
        | "permutations" | "end" => Invocant::First,
        "comb" | "split" => Invocant::Second,
        "map" | "grep" | "first" | "reduce" | "produce" | "deepmap" | "duckmap" | "nodemap"
        | "head" | "tail" | "skip" | "pick" | "roll" => Invocant::Rest,
        "join" => Invocant::RestArray,
        "reverse" | "sort" | "unique" | "repeated" | "squish" | "flat" | "min" | "max"
        | "minmax" | "sum" | "any" | "all" | "one" | "none" => Invocant::All,
        _ => return None,
    })
}

/// The one argument, or the list of several.
// Cost: O(n), n = arguments.
fn one_or_list(mut args: Vec<Value>) -> Value {
    if args.len() == 1 {
        args.remove(0)
    } else {
        Value::array(args)
    }
}

impl Interpreter {
    /// The call of the core routine `name_idx` as the call of its method, when
    /// that method is wrapped for the invocant. `None`, with the arguments
    /// still on the stack, for any other call.
    // Cost: O(1) while no method is wrapped; otherwise the wrap probe of
    // `builtin_value_wrap_chain`, plus the wrappers' own calls.
    #[inline]
    pub(super) fn try_core_sub_over_wrapped_method(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
    ) -> Option<Result<(), RuntimeError>> {
        if !self.types.has_any_wrap_chains() {
            return None;
        }
        self.core_sub_over_wrapped_method(code, name_idx, arity as usize)
    }

    /// [`Self::try_core_sub_over_wrapped_method`] once some method is wrapped.
    // Cost: as there.
    fn core_sub_over_wrapped_method(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: usize,
    ) -> Option<Result<(), RuntimeError>> {
        let method = code.const_sym(name_idx);
        if !self.types.registry().method_sym_ever_wrapped(method) {
            return None;
        }
        let start = self.stack.len().checked_sub(arity)?;
        // A wrapped routine comes back here for its innermost call.
        if self.has_function(method.as_str()) || self.routine_is_wrapped_mut(method.as_str()) {
            return None;
        }
        let args = self.stack[start..].to_vec();
        let result = self.call_wrapped_method_of_core_sub(method, args)?;
        self.stack.truncate(start);
        Some(result.map(|value| self.stack.push(value)))
    }

    /// The core routine `method` over `args` as a call of the method of that
    /// name, when the method is wrapped for the invocant.
    // Cost: O(1) while no method of the name was wrapped; otherwise O(n),
    // n = arguments, plus the wrap probe and the wrappers' own calls.
    pub(crate) fn call_wrapped_method_of_core_sub(
        &mut self,
        method: Symbol,
        mut args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        if !self.types.has_any_wrap_chains()
            || !self.types.registry().method_sym_ever_wrapped(method)
        {
            return None;
        }
        let name = method.as_str();
        let place = delegation(name)?;
        let arity = args.len();
        let leading = match place {
            Invocant::First => 0,
            Invocant::Second | Invocant::Rest | Invocant::RestArray => 1,
            // `sort { … }, 1, 2`: a leading block is the comparison.
            Invocant::All => usize::from(
                name == "sort"
                    && arity > 1
                    && matches!(
                        args[0].view(),
                        ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
                    ),
            ),
        };
        if arity <= leading {
            return None;
        }
        // Several values are reversed without the method.
        if name == "reverse" && arity > 1 {
            return None;
        }
        let rest = args.split_off(leading);
        let invocant = match place {
            Invocant::First | Invocant::Second => {
                let mut rest = rest.into_iter();
                let invocant = rest.next()?;
                args.extend(rest);
                invocant
            }
            Invocant::Rest | Invocant::All => one_or_list(rest),
            Invocant::RestArray => match one_or_list(rest) {
                list if matches!(list.view(), ValueView::Array(_, kind) if kind.is_real_array()) => {
                    list
                }
                list => Value::real_array(crate::runtime::value_to_list(&list)),
            },
        };
        let target = invocant.deref_container();
        // These two compute a plain string's answer without the method.
        if matches!(name, "chars" | "exp") && target.is_str_value() {
            return None;
        }
        self.try_builtin_value_method_wrap(&target, method, &args)
    }

    /// `target.method(args)` through the wrappers of a built-in method, or
    /// natively. `None` when neither answers.
    // Cost: O(1) over the native method while nothing is wrapped.
    pub(super) fn try_wrapped_or_native_method(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if self.types.has_any_wrap_chains()
            && let Some(result) = self.try_builtin_value_method_wrap(target, method, args)
        {
            return Some(result);
        }
        self.try_native_method(target, method, args)
    }
}

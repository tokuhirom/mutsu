use crate::value::HostValueExt;
use super::*;
use crate::token_kind::TokenKind;

impl Interpreter {
    /// Coerce an Instance operand to a numeric value via its `Numeric`/`Bridge`
    /// method. This is the single authoritative implementation shared by both the
    /// interpreter's infix-routine path (`call_infix_routine`) and the VM's arith/
    /// comparison ops (`VM::coerce_numeric_bridge_value` delegates here), so the
    /// "1 operation = 1 implementation" rule holds for Instance->numeric bridging.
    /// Non-Instance values (the hot Int/Num/Rat path) return early untouched.
    pub(crate) fn coerce_infix_operand_numeric(
        &mut self,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        // An operand that arrives as the caller's variable (`&infix:<*>`'s
        // arguments, a captured-candidate dispatcher's fallback) is read
        // through its `VarRef` / container cell: left wrapped, an object failed
        // every check below and numified to itself, then to 0.
        let value = value.unwrap_varref().clone().into_deref();
        // A pure positional list (List/Array/Seq) in numeric context coerces to
        // its element count: `(1,2,3) <=> (1,2,4)` is `3 <=> 3` (Same) and
        // `(1,2,3) == (1,2,4)` is `3 == 3` (True), NOT an element-wise compare
        // (that is `cmp`). This must run before the Instance check below so the
        // numeric comparison ops (`== != < > <= >= <=>`) see the elem count.
        //
        // The count reads an Array's live range, which another thread's
        // `push`/`shift` rewrites under the container's stripe: take the same
        // stripe first (a leaf read, no user code), or even locating the range
        // can see it torn mid-update (#11210). One relaxed load and no lock
        // until a second mutator thread exists; nothing for a non-container.
        let structure = if crate::value::container_lock::multi_mutator_threads_live()
            && matches!(value.view(), ValueView::Array(..))
        {
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, &value)
        } else {
            None
        };
        if let Some(items) = value.as_list_items() {
            return Ok(Value::int(items.len() as i64));
        }
        drop(structure);
        // An enum VALUE (e.g. `CBOR_Tag_Invalid_8Byte` from `enum CBORMinMax
        // (... => 18446744073709551615, ...)`) numifies to its underlying
        // value, matching Raku's `Enumeration` role — `$n == SomeEnumValue`
        // must compare numerically, not fall through the generic same-variant
        // check below (which sees `Int`/`BigInt` vs `Enum` as different
        // variants and numifies both to `f64`, losing precision for values
        // outside f64's exact-integer range — `CBOR::Simple`'s malformed-tag
        // detection compares a decoded `u64::MAX` tag number against exactly
        // such an enum constant). Recurse in case the underlying value is
        // itself something this function further coerces (e.g. an Instance).
        if let ValueView::Enum { value: ev, .. } = value.view() {
            return self.coerce_infix_operand_numeric(ev.to_value());
        }
        if !matches!(value.view(), ValueView::Instance { .. }) {
            // A role mixin over an object whose class (or whose role) defines
            // `Numeric` numifies through it, like the bare object does.
            if self.types.mixin_role_has_method(&value, "Numeric")
                || self.mixin_inner_instance_has_user_method(&value, "Numeric")
            {
                return self
                    .call_method_with_values(value.clone(), "Numeric", vec![])
                    .or_else(|_| self.call_method_with_values(value.clone(), "Bridge", vec![]))
                    .or(Ok(value));
            }
            return Ok(value);
        }
        // A `Date`, and one of a class derived from it, numifies to its day count, its native `Numeric` row:
        // answer it here rather than after two role checks and a dynamic
        // `.Numeric` call (`$start == $date` was ~18x slower than rakudo).
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = value.view()
            && (class_name == crate::sym!("Date")
                || crate::value::temporal_core::is_date(&attributes.as_map()))
            && !self.has_user_method(class_name.as_str(), "Numeric")
        {
            let (year, month, day) =
                crate::value::temporal_core::date_attrs(&attributes.to_map());
            return Ok(Value::int(crate::value::temporal_core::daycount(
                year, month, day,
            )));
        }
        // A subclass of native Version stores its comparable payload in the
        // instance attributes. Use that payload for the shared numeric
        // comparison routines, while leaving a user-defined Numeric method
        // in charge when one exists on the subclass.
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = value.view()
            && let Some(payload) = attributes.as_map().get(crate::sym!("__mutsu_version_value"))
            && !self.has_user_method(class_name.as_str(), "Numeric")
        {
            return Ok(payload.clone());
        }
        // A Buf/Blob is Positional too, so it numifies to its element count in
        // exactly the same way: `Buf.new(1,2,3,4,5) == 5` is True (rakudo), and
        // `+$buf` already agrees. TestServer's
        // `if $in-buf.subbuf($header-end + 4) == $length` relies on it.
        if Self::is_buf_value(&value) {
            return Ok(Value::int(Self::extract_buf_bytes(&value).len() as i64));
        }
        // Unhandled Failure: throw the stored exception.
        if let Some(err) = self.failure_to_runtime_error_if_unhandled(&value) {
            return Err(err);
        }
        // A `Match` numifies as its text does (`1/2`, `0x10`): a text that is
        // no number is a Failure.
        if let Some(text) = value.match_str_value() {
            let text = text.to_string_value();
            return Ok(crate::runtime::str_numeric::parse_raku_str_to_numeric(&text)
                .unwrap_or_else(|| crate::builtins::methods_0arg::str_numeric_failure(&text)));
        }
        // An `Int` subclass instance is an `Int`: Rakudo's `Int` infix candidates
        // win its dispatch, so it operates as its `Int` payload rather than
        // through the generic `Real` candidates' `.Bridge` (which is a Num, and
        // made `IntSub.new(1) / IntSub.new(0)` a Num division by zero).
        if let Some(payload) = crate::builtins::native_base::numeric_subclass_payload(&value) {
            return Ok(payload);
        }
        // A list or a hash that counts its elements by a method of its own.
        if let ValueView::Instance { class_name, .. } = value.view()
            && (value.instance_has_hash_storage() || value.is_iterable_instance())
            && !self.has_user_method(class_name.as_str(), "Numeric")
            && let Some(number) =
                self.number_by_own_elems(&value, class_name.as_str(), "Numeric", &[])
        {
            return number;
        }
        // Without one it is the count of its elements.
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = value.view()
            && !self.has_user_method(class_name.as_str(), "Numeric")
        {
            let map = attributes.as_map();
            let storage = map
                .get(crate::symbol::wk::array_storage())
                .or_else(|| map.get(crate::symbol::wk::hash_storage()))
                .cloned();
            drop(map);
            if let Some(storage) = storage {
                return self.coerce_infix_operand_numeric(storage);
            }
        }
        // Coerce when the type is known Real/Numeric OR the class defines a
        // user `Numeric` method (e.g. `class Blue { method Numeric { 3 } }`).
        let known_numeric =
            self.type_matches_value("Real", &value) || self.type_matches_value("Numeric", &value);
        let has_numeric_method = if let ValueView::Instance { class_name, .. } = value.view() {
            self.has_user_method(&class_name.to_string(), "Numeric")
        } else {
            false
        };
        if !known_numeric && !has_numeric_method {
            // DateTime has a native Numeric method, but it also has dedicated
            // temporal infix candidates (`DateTime - DateTime`, in particular)
            // that must see the original operands. `num_eq_values` invokes its
            // Numeric method only in its DateTime-specific equality fallback.
            if matches!(value.view(), ValueView::Instance { attributes, .. }
                if crate::value::temporal_core::is_datetime(&attributes.as_map()))
            {
                return Ok(value);
            }
            // Some built-in value types expose a native `Numeric` method
            // without doing the `Numeric` role or registering a user method.
            // Give that candidate the same chance before declaring the generic
            // infix candidate unresolved.
            if let Ok(numified) = self.call_method_with_values(value.clone(), "Numeric", vec![]) {
                return Ok(numified);
            }
            // The generic numeric infix candidates end in `.Numeric`, so an
            // otherwise opaque object must fail their dispatch rather than
            // reaching the structural / `to_float_value` fallback (which used
            // to make `Opaque.new == Opaque.new` answer False and `+` yield 0).
            // This deliberately applies only to instances: non-numeric Str
            // operands retain the lenient `==` behavior needed for mutsu's
            // bare-string enum representation.
            let class_name = match value.view() {
                ValueView::Instance { class_name, .. } => class_name.resolve(),
                _ => unreachable!("non-instance values return before numeric coercion"),
            };
            return Err(crate::runtime::numeric_no_match_error(&class_name));
        }
        // For an object that does `Real`, rakudo's generic infix candidates are
        // written in terms of `.Bridge` (`multi sub infix:<+>(Real \a, Real \b)
        // { a.Bridge + b.Bridge }`), NOT `.Numeric` — a `Real` subclass that
        // defines both is added through `Bridge`. Everything else (a plain
        // object with a user `method Numeric`) keeps `Numeric` first.
        if self.type_matches_value("Real", &value)
            && let Ok(bridged) = self.call_method_with_values(value.clone(), "Bridge", vec![])
        {
            return Ok(bridged);
        }
        match self.call_method_with_values(value.clone(), "Numeric", vec![]) {
            Ok(n) => Ok(n),
            Err(numeric_err) => match self.call_method_with_values(value.clone(), "Bridge", vec![]) {
                Ok(n) => Ok(n),
                // A user `Numeric` that dies (or an instance that cannot
                // numify) fails the operator, as rakudo's `.Numeric` call does.
                Err(_) if has_numeric_method => Err(numeric_err),
                Err(_) => Ok(value),
            },
        }
    }


    /// The ASCII spelling of a Unicode infix alias. The parser accepts both
    /// spellings of each of these, and rakudo resolves them to a single routine
    /// — `&infix:<≅>.name` is `infix:<=~=>` — so a call that reaches an operator
    /// by *name* has to agree. Without it `&infix:<≅>(1, 1)` and
    /// `&CALLER::LEXICAL::("infix:<≅>")` (which is how `Test.rakumod`'s `cmp-ok`
    /// turns its string operator into a callable) built an `Ident("≅")` binary
    /// no compiler arm claimed, and died with "Two terms in a row".
    pub(crate) fn normalize_unicode_infix(op: &str) -> &str {
        match op {
            "\u{2A75}" => "==",
            "\u{2A76}" => "===",
            "\u{2260}" => "!=",
            "\u{2264}" => "<=",
            "\u{2265}" => ">=",
            "\u{2245}" => "=~=",
            "\u{2212}" => "-",
            "\u{00D7}" => "*",
            "\u{00F7}" => "/",
            "\u{2218}" => "o",
            "\u{21D2}" => "=>",
            "\u{2026}" => "...",
            "\u{2026}^" => "...^",
            "^\u{2026}" => "^...",
            "^\u{2026}^" => "^...^",
            other => other,
        }
    }


    /// Whether `op` is a sequence operator, in either spelling.
    // Cost: O(1), a string match.
    pub(crate) fn is_sequence_infix(op: &str) -> bool {
        matches!(
            Self::normalize_unicode_infix(op),
            "..." | "...^" | "^..." | "^...^"
        )
    }

    /// Apply a hyper meta-operator elementwise. `inner` is the inner operator
    /// (e.g. `+`), and `dwim_left`/`dwim_right` indicate which side may be
    /// recycled (the pointy end of `»`/`«`).
    pub(crate) fn apply_hyper_infix(
        &mut self,
        inner: &str,
        dwim_left: bool,
        dwim_right: bool,
        left: &Value,
        right: &Value,
    ) -> Result<Value, RuntimeError> {
        let left_list = Self::value_to_list(left);
        let right_list = Self::value_to_list(right);
        let left_len = left_list.len();
        let right_len = right_list.len();
        if left_len == 0 && right_len == 0 {
            return Ok(Value::array(Vec::new()));
        }
        let result_len = if !dwim_left && !dwim_right {
            if left_len != right_len {
                return Err(crate::vm::vm_hyper_ops::hyperop_nondwim_error(
                    left_len, right_len, inner,
                ));
            }
            left_len
        } else if dwim_left && dwim_right {
            std::cmp::max(left_len, right_len)
        } else if dwim_right {
            left_len
        } else {
            right_len
        };
        let mut results = Vec::with_capacity(result_len);
        for i in 0..result_len {
            let l = if left_len == 0 {
                Value::int(0)
            } else {
                left_list[i % left_len].clone()
            };
            let r = if right_len == 0 {
                Value::int(0)
            } else {
                right_list[i % right_len].clone()
            };
            let infix_name = format!("infix:<{}>", inner);
            let pair_result = if let Some(v) =
                self.resolve_function_with_types(&infix_name, &[l.clone(), r.clone()])?
            {
                self.call_routine_def(&v, vec![l, r])?
            } else if inner == "=~=" || inner == "\u{2245}" {
                // `=~=` needs $*TOLERANCE (self), so the static reduction table
                // cannot host it (its `op=` catch-all would also mis-strip it).
                self.approx_eq_values(l, r)?
            } else {
                Self::apply_reduction_op(inner, &l, &r)?
            };
            results.push(pair_result);
        }
        // Preserve List kind when the inputs are Lists (not real Arrays), so the
        // function form `infix:<»+«>((1,2,3),(4,5,6))` returns a List just like
        // the operator form `(1,2,3) »+« (4,5,6)`.
        let left_is_array = matches!(
            left.view(),
            ValueView::Array(_, crate::value::ArrayKind::Array)
        );
        let right_is_array = matches!(
            right.view(),
            ValueView::Array(_, crate::value::ArrayKind::Array)
        );
        if !left_is_array && !right_is_array {
            Ok(Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(results)),
                crate::value::ArrayKind::List,
            ))
        } else {
            Ok(Value::real_array(results))
        }
    }
}

pub(super) fn build_infix_expr(op: &str, left: Value, right: Value) -> Expr {
    if op == "∉" {
        return Expr::Unary {
            op: TokenKind::Bang,
            expr: Box::new(Expr::Binary {
                left: Box::new(Expr::Host(crate::ast::HostValue::new(left))),
                op: TokenKind::SetElem,
                right: Box::new(Expr::Host(crate::ast::HostValue::new(right))), form: Default::default(),
            }), word: false,
        };
    }
    if op == "∌" {
        return Expr::Unary {
            op: TokenKind::Bang,
            expr: Box::new(Expr::Binary {
                left: Box::new(Expr::Host(crate::ast::HostValue::new(left))),
                op: TokenKind::SetCont,
                right: Box::new(Expr::Host(crate::ast::HostValue::new(right))), form: Default::default(),
            }), word: false,
        };
    }
    if let Some(inner) = op.strip_prefix("![")
        && let Some(inner) = inner.strip_suffix(']')
    {
        return Expr::Unary {
            op: TokenKind::Bang,
            expr: Box::new(build_infix_expr(inner, left, right)), word: false,
        };
    }
    if let Some(inner) = op.strip_prefix('!')
        && !inner.is_empty()
    {
        return Expr::Unary {
            op: TokenKind::Bang,
            expr: Box::new(build_infix_expr(inner, left, right)), word: false,
        };
    }
    if op == "⊈" {
        return Expr::Unary {
            op: TokenKind::Bang,
            expr: Box::new(build_infix_expr("⊆", left, right)), word: false,
        };
    }
    if op == "⊉" {
        return Expr::Unary {
            op: TokenKind::Bang,
            expr: Box::new(build_infix_expr("⊇", left, right)), word: false,
        };
    }
    if op == "⊄" {
        return Expr::Unary {
            op: TokenKind::Bang,
            expr: Box::new(build_infix_expr("⊂", left, right)), word: false,
        };
    }
    if op == "⊅" {
        return Expr::Unary {
            op: TokenKind::Bang,
            expr: Box::new(build_infix_expr("⊃", left, right)), word: false,
        };
    }
    Expr::Binary {
        left: Box::new(Expr::Host(crate::ast::HostValue::new(left))),
        op: infix_token(op),
        right: Box::new(Expr::Host(crate::ast::HostValue::new(right))), form: Default::default(),
    }
}

pub(super) fn infix_token(op: &str) -> TokenKind {
    match crate::runtime::Interpreter::normalize_unicode_infix(op) {
        "+" => TokenKind::Plus,
        "-" => TokenKind::Minus,
        "*" | "×" => TokenKind::Star,
        "/" | "÷" => TokenKind::Slash,
        "**" => TokenKind::StarStar,
        "%" => TokenKind::Percent,
        "%%" => TokenKind::PercentPercent,
        "!%%" => TokenKind::BangPercentPercent,
        "==" => TokenKind::EqEq,
        "=" => TokenKind::EqEq,
        "!=" => TokenKind::BangEq,
        "===" | "=:=" => TokenKind::EqEqEq,
        "~" => TokenKind::Tilde,
        "+&" => TokenKind::BitAnd,
        "+|" => TokenKind::BitOr,
        "+^" => TokenKind::BitXor,
        "(|)" | "∪" => TokenKind::SetUnion,
        "(+)" | "⊎" => TokenKind::SetAddition,
        "(&)" | "∩" => TokenKind::SetIntersect,
        "(.)" | "⊍" => TokenKind::SetMultiply,
        "(-)" | "∖" => TokenKind::SetDiff,
        "(^)" | "⊖" => TokenKind::SetSymDiff,
        "(elem)" | "∈" => TokenKind::SetElem,
        "(cont)" | "∋" => TokenKind::SetCont,
        "(<=)" | "⊆" => TokenKind::SetSubset,
        "(>=)" | "⊇" => TokenKind::SetSuperset,
        "(<)" | "⊂" => TokenKind::SetStrictSubset,
        "(>)" | "⊃" => TokenKind::SetStrictSuperset,
        "..." => TokenKind::DotDotDot,
        "...^" => TokenKind::DotDotDotCaret,
        ".." => TokenKind::DotDot,
        "..^" => TokenKind::DotDotCaret,
        "^.." => TokenKind::CaretDotDot,
        "^..^" => TokenKind::CaretDotDotCaret,
        "+<" => TokenKind::BitShiftLeft,
        "+>" => TokenKind::BitShiftRight,
        "~&" => TokenKind::StrBitAnd,
        "~|" => TokenKind::StrBitOr,
        "~^" => TokenKind::StrBitXor,
        "~<" => TokenKind::StrShiftLeft,
        "~>" => TokenKind::StrShiftRight,
        "?&" => TokenKind::BoolBitAnd,
        "?|" => TokenKind::BoolBitOr,
        "?^" => TokenKind::BoolBitXor,
        "<=>" => TokenKind::LtEqGt,
        "<" => TokenKind::Lt,
        ">" => TokenKind::Gt,
        "<=" => TokenKind::Lte,
        ">=" => TokenKind::Gte,
        "~~" => TokenKind::SmartMatch,
        "&&" => TokenKind::AndAnd,
        "||" => TokenKind::OrOr,
        "^^" => TokenKind::XorXor,
        "//" => TokenKind::SlashSlash,
        _ => TokenKind::Ident(op.to_string()),
    }
}

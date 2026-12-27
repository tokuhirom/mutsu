use super::*;

impl Interpreter {

    pub(crate) fn dispatch_encoding_registry_register(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let encoding_val = args.first().cloned().unwrap_or(Value::NIL);
        // The encoding is a type object (Package) or class instance.
        // We need to call .name and .alternative-names on it to get registration info.
        let enc_name = self.call_method_with_values(encoding_val.clone(), "name", vec![])?;
        let enc_name_str = enc_name.to_string_value();

        let alt_names_val = self
            .call_method_with_values(encoding_val.clone(), "alternative-names", vec![])
            .unwrap_or(Value::array(Vec::new()));
        let alt_names: Vec<std::borrow::Cow<'static, str>> = match alt_names_val.view() {
            ValueView::Array(items, ..) => items.iter().map(|v| v.to_string_value().into()).collect(),
            ValueView::Slip(items) => items.iter().map(|v| v.to_string_value().into()).collect(),
            _ => Vec::new(),
        };

        let entry = super::super::EncodingEntry {
            name: enc_name_str.into(),
            alternative_names: alt_names,
            user_type: Some(encoding_val),
            object: Default::default(),
        };

        match self.io.register_encoding(entry) {
            Ok(()) => Ok(Value::NIL),
            Err(conflicting_name) => {
                let mut ex_attrs = HashMap::new();
                ex_attrs.insert("name".to_string(), Value::str(conflicting_name.clone()));
                let ex = Value::make_instance(
                    crate::sym!("X::Encoding::AlreadyRegistered"),
                    ex_attrs,
                );
                let mut err = RuntimeError::new(format!(
                    "Encoding '{}' is already registered",
                    conflicting_name
                ));
                err.exception = Some(Box::new(ex));
                Err(err)
            }
        }
    }


    /// Implements the `.toggle` method.
    ///
    /// method toggle(*@conditions, Bool :$off --> Seq)
    ///
    /// Iterates over the invocant, toggling whether values are emitted based
    /// on Callable conditions. The switch starts "on" (unless :off is given).
    /// Each value is tested by the current condition; the switch is set to the
    /// result. When the switch toggles (changes state), the next condition is
    /// used. Values are emitted when the switch is "on".
    pub(crate) fn dispatch_toggle(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // Get items to iterate over
        let items = match target.view() {
            // Non-iterable scalar: treat as a single-element list
            ValueView::Int(_)
            | ValueView::Num(_)
            | ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigInt(_)
            | ValueView::BigRat(..)
            | ValueView::Complex(..)
            | ValueView::Nil => vec![target.clone()],
            // ADR-0040 slices 1-2: `target` is `.toggle`'s own RECEIVER, so it
            // is decomposed into ITS elements — a question the itemization it
            // may carry as an element of some other container has no say in.
            // (`my @t = %(),; for @t -> \v { v.toggle }` must yield the empty
            // Seq, not a one-element Seq holding the itemized empty hash.)
            // The stage of another call (`.toggle(...).toggle(...)`): its
            // elements are not there yet, so it is read as it stands.
            ValueView::LazyList(_) => {
                return Ok(self
                    .stream_toggle(&target, args)
                    .unwrap_or_else(|| Value::seq(Vec::new())));
            }
            _ => crate::runtime::utils::value_to_list_for_receiver(&target),
        };

        // A stage over the elements: a condition is called when its element is
        // read.
        Ok(self
            .stream_toggle(&Value::array(items), args)
            .unwrap_or_else(|| Value::seq(Vec::new())))
    }
}

impl crate::runtime::io_state::IoState {
    pub(crate) fn dispatch_encoding_registry_find(
        &self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let name = args
            .first()
            .map(|v| v.to_string_value())
            .unwrap_or_default();
        if let Some(entry) = self.find_encoding(&name) {
            if let Some(ref user_type) = entry.user_type {
                // User-registered encoding: return an instance of the user's type
                return Ok(user_type.clone());
            }
            let object = entry.object.get_or_init(|| {
                let mut attrs = HashMap::new();
                attrs.insert("name".to_string(), Value::str(entry.name.to_string()));
                let alt_names: Vec<Value> = entry
                    .alternative_names
                    .iter()
                    .map(|s| Value::str(s.to_string()))
                    .collect();
                attrs.insert("alternative-names".to_string(), Value::array(alt_names));
                Value::make_instance(crate::sym!("Encoding::Builtin"), attrs)
            });
            Ok(object.clone())
        } else {
            // Throw X::Encoding::Unknown
            let mut ex_attrs = HashMap::new();
            ex_attrs.insert("name".to_string(), Value::str(name.clone()));
            let ex = Value::make_instance(crate::sym!("X::Encoding::Unknown"), ex_attrs);
            let mut err = RuntimeError::new(format!("Unknown encoding '{}'", name));
            err.exception = Some(Box::new(ex));
            Err(err)
        }
    }
}

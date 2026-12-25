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
        let alt_names: Vec<String> = match alt_names_val.view() {
            ValueView::Array(items, ..) => items.iter().map(|v| v.to_string_value()).collect(),
            ValueView::Slip(items) => items.iter().map(|v| v.to_string_value()).collect(),
            _ => Vec::new(),
        };

        let entry = super::super::EncodingEntry {
            name: enc_name_str,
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


    /// The next test of `.toggle`'s `*@conditions`, flattening iterable
    /// arguments one element at a time (`None` once every source is spent).
    // Cost: O(1) per call, plus one `pull-one` on an iterable source.
    fn next_toggle_test(
        &mut self,
        sources: &mut std::collections::VecDeque<ToggleSource>,
    ) -> Result<Option<Value>, RuntimeError> {
        while let Some(front) = sources.pop_front() {
            match front {
                ToggleSource::Test(v) => return Ok(Some(v)),
                ToggleSource::Iterable(v) => {
                    let iterator = self.call_method_with_values(v, "iterator", Vec::new())?;
                    sources.push_front(ToggleSource::Pulling(iterator, Default::default(), 1));
                }
                ToggleSource::Pulling(iterator, mut buffered, batch) => {
                    if buffered.is_empty() {
                        buffered = self.pull_iterator_prefix_to_vec(&iterator, batch)?.into();
                    }
                    if let Some(v) = buffered.pop_front() {
                        // Grow the pull size geometrically: a toggle that
                        // flips every few elements stays O(n) overall.
                        sources.push_front(ToggleSource::Pulling(
                            iterator,
                            buffered,
                            (batch * 2).min(4096),
                        ));
                        return Ok(Some(v));
                    }
                }
            }
        }
        Ok(None)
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
        // Extract :off named arg and collect positional callable args
        let mut start_off = false;
        let mut sources: std::collections::VecDeque<ToggleSource> = std::collections::VecDeque::new();

        for arg in args {
            match arg.view() {
                ValueView::Pair(key, value) if key == "off" => {
                    start_off = value.truthy();
                }
                // `*@conditions` flattens an iterable argument (a `xx *`
                // Seq of tests); its elements are pulled only as the
                // switch needs them, so an infinite Seq works.
                ValueView::Array(items, _) => {
                    for item in items.iter() {
                        sources.push_back(ToggleSource::Test(item.clone()));
                    }
                }
                ValueView::Seq(_) | ValueView::LazyList(_) => {
                    sources.push_back(ToggleSource::Iterable(arg.clone()));
                }
                _ => sources.push_back(ToggleSource::Test(arg.clone())),
            }
        }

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
            _ => crate::runtime::utils::value_to_list_for_receiver(&target),
        };

        let mut result: Vec<Value> = Vec::new();
        let mut switch_on = !start_off;

        let mut current: Option<Value> = self.next_toggle_test(&mut sources)?;
        for item in &items {
            if let Some(tester) = current.clone() {
                let test_value = self.call_sub_value(tester, vec![item.clone()])?;
                // A block ending in a regex literal (`{ /foo/ }`) boolifies by
                // matching the regex against its lexical topic, not by the
                // regex object being truthy.
                let test_result = self.eval_predicate_truthy(&test_value)?;

                let old_on = switch_on;
                switch_on = test_result;

                // If the switch toggled, advance to the next condition
                if switch_on != old_on {
                    current = self.next_toggle_test(&mut sources)?;
                }
            }
            // No more conditions: switch stays in its current state

            if switch_on {
                result.push(item.clone());
            }
        }

        Ok(Value::seq(result))
    }
}

/// One of `.toggle`'s `*@conditions` arguments, consumed in order.
enum ToggleSource {
    /// A Callable test.
    Test(Value),
    /// An iterable argument whose elements are the tests.
    Iterable(Value),
    /// The iterator of an iterable argument being drained.
    Pulling(Value, std::collections::VecDeque<Value>, usize),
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
                attrs.insert("name".to_string(), Value::str(entry.name.clone()));
                let alt_names: Vec<Value> = entry
                    .alternative_names
                    .iter()
                    .map(|s| Value::str(s.clone()))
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

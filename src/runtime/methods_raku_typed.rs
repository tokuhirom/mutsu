//! `.raku` of a container with a declared element type (ADR-11276 §9.185):
//! `Hash[Int,Str].new(...)`, `Array[Int].new(...)`, `array[int].new(:shape(2,), ...)`.
//! The element and key types live in the interpreter's container registry, so
//! these are the `raku` rows' interpreter answers (`collections::render_names`),
//! reached through the `Array`/`Hash` shapes and, for a shaped or itemized
//! container, through `answer_shapeless`.

use super::*;

impl Interpreter {
    /// The elements of one level of a shaped array, comma-separated, each row
    /// in brackets; `depth` counts the levels left, this one included.
    // Cost: O(n), n = chars of the rendering.
    fn shaped_rows_raku(&mut self, level: &Value, depth: usize) -> Result<String, RuntimeError> {
        let ValueView::Array(items, _) = level.view() else {
            return self.raku_element_repr(level);
        };
        let mut parts = Vec::with_capacity(items.len());
        for item in items.iter() {
            parts.push(if depth > 1 {
                format!("[{}]", self.shaped_rows_raku(item, depth - 1)?)
            } else {
                self.raku_element_repr(&item.deref_container().deitemize_element())?
            });
        }
        let comma = crate::value::raku_repr::lone_iterable_comma(items.items());
        Ok(format!("{}{comma}", parts.join(", ")))
    }

    /// The `.raku` text of a typed container, or `None` for a container with
    /// no declared type (the pure rendering answers it).
    // Cost: O(n), n = chars of the rendering, plus a registry lookup.
    pub(crate) fn typed_container_raku(
        &mut self,
        target: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        // .raku/.perl on constrained Hash
        if matches!(target.view(), ValueView::Hash(_))
            && let Some(info) = self.types.container_type_metadata(target)
            && let ValueView::Hash(map) = target.view()
        {
            return Some(self.dispatch_constrained_hash_raku(&map, &info, target.hash_is_itemized()));
        }
        // .raku/.perl on native typed shaped array (e.g. array[int])
        if matches!(
                target.view(),
                ValueView::Array(_, crate::value::ArrayKind::Shaped | crate::value::ArrayKind::ItemShaped)
            )
            && let Some(info) = self.types.container_type_metadata(target)
            && !info.value_type.is_empty()
        {
            let type_prefix = if let Some(ref dt) = info.declared_type {
                crate::value::type_arg_display_name(dt).into_owned()
            } else if crate::runtime::native_types::is_native_array_element_type(&info.value_type) {
                // Only a native element type is the lowercase `array[int]`;
                // a boxed one is `Array[Int]` (`my Int @a[3]`).
                format!("array[{}]", info.value_type)
            } else {
                format!(
                    "Array[{}]",
                    crate::value::type_arg_display_name(&info.value_type)
                )
            };
            // Rakudo renders a shaped array as
            //   array[int].new(:shape(4,), [1, 2, 3, 4])           # 1-D
            //   array[int].new(:shape(2, 2), [1, 2], [3, 4])       # 2-D
            // i.e. `:shape(<dims>)` (a single dim gets a trailing comma, being a
            // 1-element list), then the data: the whole bracket for 1-D, or each
            // first-dimension slice as a separate positional arg for N-D.
            let shape = crate::runtime::methods_signature_shaped::infer_array_shape(target).unwrap_or_default();
            let shape_str = if shape.len() == 1 {
                format!("{},", shape[0])
            } else {
                shape
                    .iter()
                    .map(|d| d.to_string())
                    .collect::<Vec<_>>()
                    .join(", ")
            };
            let data = match self.shaped_rows_raku(target, shape.len().max(1)) {
                Ok(level) if shape.len() <= 1 => format!("[{level}]"),
                Ok(level) => level,
                Err(e) => return Some(Err(e)),
            };
            return Some(Ok(Value::str(format!(
                "{type_prefix}.new(:shape({shape_str}), {data}){}",
                crate::builtins::methods_0arg::raku_repr::shaped_item_suffix(target)
            ))));
        }
        // .raku/.perl on constrained regular Array (e.g. Array[Int])
        if matches!(target.view(), ValueView::Array(_, kind) if !kind.is_shaped())
            && let Some(info) = self.types.container_type_metadata(target)
            && !info.value_type.is_empty()
            && let ValueView::Array(items, kind) = target.view()
        {
            // A hole renders as the container's `is default(...)` value, not
            // the element type object the slot holds (`items_with_default`).
            let items = items.items_with_default(kind).into_owned();
            let inner = match items
                .iter()
                .map(|item| self.raku_argument_repr(item))
                .collect::<Result<Vec<_>, _>>()
            {
                Ok(parts) => parts.join(", "),
                Err(e) => return Some(Err(e)),
            };
            // A subclass instantiation (`class P is Array; P[Int].new`) renders
            // under `Array[T]`, as rakudo's `Array.raku` names the typed
            // container, not the subclass.
            let type_name = match info.declared_type {
                // `my Str @a is Array[Int]` is an `Array[Int][Str]`, written
                // by its own element type.
                Some(dt)
                    if (dt.starts_with("Array[") || dt.starts_with("array["))
                        && !dt.contains("][") =>
                {
                    crate::value::type_arg_display_name(&dt).into_owned()
                }
                _ => format!(
                    "Array[{}]",
                    crate::value::type_arg_display_name(&info.value_type)
                ),
            };
            // A jagged array names its shape and lists its rows (#25111).
            if let Some(shape) = crate::value::shaped_array::jagged_array_shape(target) {
                let dims: Vec<String> = shape
                    .iter()
                    .map(|d| d.map_or_else(|| "*".to_string(), |n| n.to_string()))
                    .collect();
                let comma = if items.len() == 1 { "," } else { "" };
                return Some(Ok(Value::str(format!(
                    "{type_name}.new(:shape({}), ({inner}{comma}))",
                    dims.join(", ")
                ))));
            }
            return Some(Ok(Value::str(format!("{type_name}.new({inner})"))));
        }
        None
    }
}

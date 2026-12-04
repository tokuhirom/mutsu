# A parameter's binding shape is decided below the bytecode

A compiled routine carries one answer per parameter: how its `$` parameter
holds the value bound to it (itemize, keep, decont, or resolve a user
type). A closure carries the parameters the light bind may serve. Both are
settled from the declaration when the code is built. They were computed by
the VM, though, so the bytecode (`opcode.rs`) and `Value` named
`crate::vm` and `Interpreter` to build them, which are two of the upward
edges #10779 removes.

The declaration-only half now lives in a leaf module, `param_bind_shape`:

- `ScalarParamBind` and `scalar_param_bind`;
- `name_is_itemize_exempt`, `nominal_base` and
  `nominal_type_skips_item_wrap`;
- `LightDefParam` and `light_def_params`;
- the plain-parameter predicates that `light_closure_shape` and the closure
  entry binder share.

The VM keeps the binding itself and re-exports the types it uses.
`Interpreter::scalar_param_bind` and `name_is_itemize_exempt` now
delegate, so each answer still has one implementation.

The `check-layer-deps` baseline drops to 45 upward references in 12 files.

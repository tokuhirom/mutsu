# Two more name tables move below the parser

The parser asked the runtime two questions that only need a fixed name
table. Both tables now live in leaf modules below the parser (#10779).

- Does rakudo declare `infix:<name>` as a routine? The parser asks when it
  decides a custom infix. The table, `core_infix_names`, moves out of
  `runtime/` unchanged.
- Is a bare name a NativeCall C type? `constant` asks, to register a type
  alias. The table is `CType` and its `from_type_name` mapping. They move to
  a new `c_types` module, and `runtime::nativecall` re-exports `CType` for
  the marshalling code.

The `check-layer-deps` baseline drops to 49 upward references in 12 files.

# Positional-subclass storage delegation joins receiver classification

Whether an `is Array` / `is List` instance answers a method itself or through
its backing storage (`is_type_identity_method`, `delegates_to_array_storage`,
`consumes_receiver_iterator`, `positional_subclass_iteration_source`) is a
choice of the value the call is made on. These helpers move unchanged from
the call-method op file into `src/vm/vm_receiver_classify.rs` (ADR-21132 D5),
so the op file no longer holds their method-name lists. No behaviour changes.

Part of #11276 and #21132 (D6 condition 2).

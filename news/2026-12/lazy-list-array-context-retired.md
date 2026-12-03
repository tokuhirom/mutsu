# The array-context lazy list is gone

ADR-19760 S3c. Since S2 every `@` store keeps a lazy source as the tail of
an `Array`, and since S3a/S3b nothing builds an array-context `LazyList` any
more. This change deletes the machinery that existed only for one:

- the `LazyList::array_context` flag and the container descriptor
  (`LazyArrayDescriptor`) it carried, with every reader that branched on them
  (rendering, `.WHAT`, `.eager`, `eqv`, sinking, indexing, element itemization,
  push refusal, `:exists`);
- `reify_lazy_array_slot` / `restore_lazy_array_slot`, which turned a lazy `@`
  slot into a temporary `Array` for an element store or `:delete` and then
  rebuilt a list around it;
- the front-mutation restitch (`vm_lazy_front_mutate.rs`), which did the
  same for `shift`/`unshift`/`prepend`/`splice`;
- the per-list `:delete` index set and `extend_sequence_cache`, which only
  those paths used.

About a thousand lines go. A lazy `@` array is now always one representation:
an `Array` whose `ArrayData` carries its reified prefix and its lazy tail.

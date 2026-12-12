# An object hash's key type lives on the hash, not under its name

`my %h{Int}` used to record its key type twice: on the hash itself
(`HashData::key_type`) and in an env entry keyed by the variable's name
(`__mutsu_hash_key_type::%h`). Every subscript store, delete and
reassignment asked the name-keyed entry, so the entry had to be saved and
restored around blocks, loop bodies, package blocks, class bodies and unit
modules, and kept out of closure captures, so that it followed the variable
it described.

The key type now has one home, the hash (#21148, ADR-0097 §19). A reader
asks the hash the slot holds, or the one the name resolves to, and the
declaration tags its slot's hash before its first store. The namespace,
its save and restore sites and its shadow-meta prefix are gone.
`t/collections/hash/object-hash-key-type-on-the-hash.t` pins the shapes
that depended on the old record: reassignment, a hoisted sub, a routine's
own same-named hash next to a caller's captured one, loop re-declaration, a
class-body static, a shaped hash and a parameter.

# A list's `.hash` keys a type object as `""` on every route

`(Int, 1).hash` warned "Use of uninitialized value of type Int in string
context" and built `{"" => 1}` only because a name check in one VM opcode
answered it; the same call on an array in a variable (`@a.hash`) built
`{(Int) => 1}` without a warning. The `hash`/`Hash` rows now send a list
holding a type object to the interpreter's hash builder, which warns (or calls
a user `Str`), and the VM check is gone (ADR-11276 §9.255).

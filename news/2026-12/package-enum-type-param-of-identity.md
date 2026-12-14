# `.of` / `.keyof` of a type parameterized by a package-scoped enum is the enum

`module M { enum E <a b> }` names its enum `E`, but registers it as `M::E`. A
parameterized type such as `Hash[Str, E]` shows the declared name, and `.keyof` /
`.of` built a bare package stub named `E` from it. So `Hash[Str,E].keyof === E` was
false, and a `multi f(E)` candidate refused the type object. They now return the
enum's own type object. The limit: if two packages declare an enum under the same
name, the stub is still returned. This fixes Protocol::Postgres `t/02-roundtrip` and
`t/03-vectors`. Fixes #22170.

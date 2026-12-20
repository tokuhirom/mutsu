# An exported `our proto` keeps its dispatcher and `is rw` writeback

`our proto kind(|) is export {*}` with `multi` candidates in a module broke
when called from the importer, which reaches it as `KO::kind`: `callsame` in
a candidate died "not in the dynamic scope of a dispatcher", and an
`is rw` argument (`our proto bump($x is rw)`) was not written back. The
candidate gathers looked for `<pkg>::KO::kind/…` keys instead of the
package's own `KO::kind/…`, and the `{*}` redispatch rebuilt the rw
argument from a proto parameter that a `{*}`-only proto never binds. Both
now follow the qualified name and the call site's sources (#22901).

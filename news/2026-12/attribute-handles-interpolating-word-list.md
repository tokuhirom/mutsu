# `handles«...»` on an attribute

An attribute's `handles` trait accepted `<...>` word lists but not the
interpolating `«...»` / `<<...>>` ones, and the declaration failed with "Two
terms in a row". The interpolating list is now evaluated when the class is
composed: its words are delegated methods, and a colon pair in it renames one,
so `handles«fg bg :bg-pattern<pattern>»` exposes `bg-pattern` as the delegate's
`pattern`. A colon pair in a `handles` list computed by an expression renames
too. Vikna's `Vikna::Widget` declares its attribute delegation this way.

# A bare-file module's export wins over its class body's same-named sub

`use IConv` imported the wrong `iconv`. The module file declares
`class IConv` with a lexical 5-argument native `sub iconv` in its body, and
an exported 1-argument `sub iconv` at the top level. A bare-file module's
exports are GLOBAL routines, but the importer looked first under
`IConv::iconv`, which is where the class body's lexical sub is registered,
so `iconv($buf, :from, :to)` died with an arity error.

The import now keeps only the routines the module's own export alias family
holds, so the class body's sub is never imported in place of the export.
IConv's `t/03-iconv.t` passes.

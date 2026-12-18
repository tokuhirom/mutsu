# A `CArray` element ref passes a typed parameter on every call

A `CArray` element bound with `:=` (a Proxy) passed a typed parameter such as
`UInt:D` on the first call of a routine, then failed with "Type check failed ...
(Proxy)" on later calls, because the cached positional fast path skipped the
FETCH. Proxy arguments now always go through the general binder. This fixes
CSS::Properties, CSS::Stylesheet and CSS::TagSet.

# The early late-row walk reads a row flag instead of a name list

The by-name method dispatch asked the late rows of seventeen methods
(`Junction.THREAD`, `Cool.encode`, `Any.head`/`tail`/`fmt`, the revision 6.e
methods, ...) ahead of its own arms, selected by a hard-coded list of names.
Those rows now carry an `MRO_EARLY` flag and the dispatch reads it from the
method table, so a new late row is registered in one place (ADR-11276
§9.246). Behaviour is unchanged.

# Storing an object into a scalar skips the itemization probes

A `$t = $o` store of a plain object ran two value decodes on the fast store
path: the identity re-store check for arrays and the itemization step, whose
only work for an object is to mark an Array or Hash subclass. The store now
asks the object's attribute layout once and keeps a plain object as it is.
The tag tests the scalar read and store paths ask several times per
operation (`is_plain_local_read`, `is_inert_scalar_store_payload` and three
others) became one shift-and-test against a kind mask. A `$t = $o` loop
costs 1,237 instead of 1,443 instructions per iteration, and `$t = $s` with
a `Str` 1,074 instead of 1,094 (callgrind slope, profiling build).

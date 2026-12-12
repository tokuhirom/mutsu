# The slow-path ratchet counts the VM's wrapper calls too

`scripts/check-slow-path.py` (#11510) counted the `call_method_with_values(` call sites under
`src/vm/` but deliberately skipped `vm_call_method_with_values(`, the VM's wrapper around the
same by-name dispatcher. Its ten call sites (Bag/Hash subclass storage delegation, `Str` and
`message` on an exception value, `Range` endpoint `Bridge`, and the compiled-method tail) had
no baseline row, so nothing stopped new ones from appearing. They are now a third kind, `vmw`,
with their own rows in `scripts/slow-path-baseline.txt`; like the other kinds, the counts may
only fall. The re-cut also drops a `todo` row that had already reached zero. Part of #20195.

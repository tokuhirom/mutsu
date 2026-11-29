# TRIR runs `nqp::index`, `strtocodes`, `strfromcodes` and `p6scalarwithvalue` as typed ops

Every non-word string JSON::Fast decodes passes through `nqp::index` (find the closing quote),
`nqp::strtocodes` (decompose the slice into a fresh `NFD`) and `nqp::strfromcodes` (build the
result). Every value it stores into an array or a hash is wrapped by `nqp::p6scalarwithvalue`.
TRIR had no typed form for any of the four, so each call went through the generic `nqp::`
dispatch: the operands in an argument vector, a queue check, a REPR check, and a walk of the
op tables by name. `nqp::index` also copied its needle into a fresh `String` each time.

Each op is now a typed TRIR op (`IndexS`, `StrToCodesS`, `StrFromCodesS`,
`P6ScalarWithValueS`) that takes its operands straight off the banks. Each op's body is one
function that both the `nqp::` table and TRIR call:

- `str_prim::nqp_index_value`, which reads a `Str` needle where it lies;
- `nqp_ops_text::nqp_strtocodes`;
- `nqp_ops_text::nqp_strfromcodes`;
- `nqp_ops_list::nqp_p6scalarwithvalue`.

`bench-json-fast-decode` (+jit, callgrind, one workload): 1,161,075,783 → 1,079,379,641
instructions (-7.0%). `t/vm/codegen/adr0112-trir-str-value-ops.t` pins the four ops against
the untyped path and rakudo.

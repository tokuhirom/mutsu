# Hot value checks read typed peeks instead of the general view

ADR-22594 slice 3, part 4. A per-call-site count of which value kinds still reached the
out-of-line `view_kind` showed code values, strings, arrays and named-argument pairs passing
through about thirty hot checks that wanted one variant only. Those checks now read the tag or
the payload directly, through two new typed peeks (`Value::as_hash`, `Value::as_string_pair`)
and the existing ones: array and hash arguments in the multi-dispatch key and the aggregate
admissions, the GC edge trace, constructor named arguments, indirect calls on a `Sub`, type
names, `Str` comparison and core type checks on a `Bool`.

On the reduced Grid-graph run `view_kind` calls fell from 22.8M to 13.0M (38.1M before
slice 3), which meets the close condition of ADR-22594 Amendment 1.

# More hot value checks skip the general view

ADR-22594 slice 3, part 2: the next twelve callers of the out-of-line `view_kind` (calling a code
value, the boot-object invocant test, junction unwrapping, the accessor lane lookup, plain-lane
argument keys, `compare_values`, `is_match_instance`, the plain-aggregate `GetLocal` path,
`value_type_name` for an instance, and overlay-container adoption) answer from the tag or the
instance header first. Together with part 1, `view_kind` calls on the reduced Grid-graph run fell
from 34.8M to 23.4M (-33%).

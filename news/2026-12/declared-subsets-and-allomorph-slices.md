# Declared subsets of a packaged metaclass, and slices from an `IntStr`

A declarator exported through `EXPORTHOW::DECLARE` makes a subset again when its metaclass has a package in its name, such as `MetamodelX::Protocol`. The type matched nothing and had no `.^refinement`, which broke the Protocol distribution.

`@a[0][$c..^3] = 'a', 'b'` stores its values again when `$c` is an `IntStr` such as `<1>`. The same holds for a range whose ends are other numbers (`1.5..2.5`). A bind through any range below another subscript, `@a[0][1..2] := (8, 9)`, was lost in the same way and now works.

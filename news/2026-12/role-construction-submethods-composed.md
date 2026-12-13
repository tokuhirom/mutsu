# A role's `submethod DESTROY` is callable on the consuming class at 6.d

A role's `BUILD`, `TWEAK` and `DESTROY` submethods compose into the consuming
class at 6.c and 6.d, like every other public submethod; only 6.e+ stops
composing submethods. mutsu composed those three only when both the class and
the role were 6.c, so at the default revision an explicit `$obj.DESTROY` or
`C.new.TWEAK` died with "No such method". The construction walk still runs
each of them once. The DB distribution, which frees connections with
`$db.DESTROY` on classes doing `role DB::Connection`, passes all its tests
(#21571).

# A module's `multi` runs on the light call lane

A `multi` called from the file that declares it had its winner remembered per
argument types and bound through the light call lane. One declared in a loaded
module did not: every call resolved the family again. The lane now takes a
winner from a loaded module too, entering the module's compilation unit for the
call, and takes a call that spells the qualified name (`Mod::f(...)`).

An entry also records the file whose call it was made for, so two files with a
private `multi` of the same name do not see each other's.

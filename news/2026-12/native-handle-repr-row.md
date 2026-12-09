# A NativeCall handle's `.REPR` and `.WHERE` come from `Mu`'s rows

`.REPR` and `.WHERE` of a NativeCall handle (a CStruct/CUnion/CArray, a native
array) were answered by a by-name arm in the method dispatcher. `Mu.WHERE`'s
row already asked the handle registry, and `Mu.REPR`'s row now does too, so
the arm is gone (ADR-11276 §9.244). Behaviour is unchanged.

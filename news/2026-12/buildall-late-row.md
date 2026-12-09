# `Mu.BUILDALL` is a method-table row

`$obj.BUILDALL(@autovivs, %attrinit)` on a `.CREATE`d instance, the step of a
hand-written `bless`, is answered by a late row of `Mu` instead of a by-name
check in the method dispatcher (ADR-11276 §9.229).

# `callsame` walks every role mixed into a value

With two roles mixed into a value that is not an instance of a class (`((5 but A) but B).m`), `callsame`, `nextsame`, `callwith` and `nextcallee` out of the newer role's method skipped the older role and went to the value's own method, or to nothing. They now reach the older role first. `.+` and `.*` likewise call the method of every role and then the value's own, where they called only the newest, and `[1, 2].+elems` answers two values instead of three.

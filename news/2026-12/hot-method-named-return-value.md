# A hot method keeps returning the value it names; `EVAL` takes any named argument

`method reset(--> True) { ... }` (or `--> Red`, an enum value) returned the
value of its last statement instead of `True` once it had run about 200 times.
DBIish has such a method, so `prepare` handed out `Any` after a while, and
ORM::ActiveRecord died with it (#24423).

`EVAL($code, :@rows, :foo)` was refused with "Cannot resolve caller EVAL".
Rakudo's `EVAL` takes named arguments it does not know, and Rakuish passes some
(#24427).

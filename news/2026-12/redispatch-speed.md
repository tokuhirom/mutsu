# Cheaper `callsame`, `nextsame`, `callwith` and `nextwith` in methods

The methods behind an ordinary override are found once per class instead of on every redispatch,
and a method that redispatches runs in the short call frame other methods have.

Also fixed: a junction that a method hands on to its parent's method now threads over that method's
parameters.

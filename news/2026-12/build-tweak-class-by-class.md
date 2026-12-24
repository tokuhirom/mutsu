# BUILD and TWEAK run class by class

Construction now finishes one class before it starts the next, base class first: its `BUILD`, its
attribute initializers, its `TWEAK`. The TWEAKs used to wait until every BUILD of the hierarchy had
run, so `has $.k = self.r` in a subclass did not see what the parent's `TWEAK` had stored in `r`.

(#23517)

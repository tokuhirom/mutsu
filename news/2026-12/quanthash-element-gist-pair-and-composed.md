# Quant hash gist renders objects inside Pair elements and under a mixin

A `Set`/`Bag`/`Mix` already rendered an object element through the element's
own `gist`, but two shapes still printed the object's default name: an object
held in a `Pair` element (`mix(E.new => 0.5)` gave `Mix(E<36> => 0.5)`), and a
quant hash with a role mixed in (`set(E.new) but R` gave `Set+{R}(E<40>)`).
The element test now looks inside a Pair, and a `but`-mixed quant hash renders
its elements through the interpreter under the composed type name, giving
rakudo's `Mix(e-gist => 0.5)` and `Set+{R}(e-gist)` (#20695).

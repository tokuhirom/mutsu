# `new-from-pairs` works on a user QuantHash subclass

`class M is MixHash {}; M.new-from-pairs("x" => 0.5)` died with
"new-from-pairs not supported on M", and the `is BagHash` form with "No such
method" (#21579). A subclass of `Set`/`SetHash`/`Bag`/`BagHash`/`Mix`/`MixHash`
now builds its base's QuantHash from the pairs and answers an instance of the
subclass carrying it as its storage, as rakudo does.

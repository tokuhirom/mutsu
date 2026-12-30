# Values of a hash's Pairs bind as Arrays, and `$!g := …` leaves a Pair alone

The Pairs of a hash hold the containers of its elements. `my @x := $pair.value`
bound the item in that container, so `for @x` ran once and `(@x, 1).flat` had two
elements; `$pair.value>>.succ` answered one nested result. Both now read the Array
or the Hash in the container (HomoGlypher, ML::Clustering).

`$!g := VALUE` stored into the container that `Pair.new($x, $!g)` had taken from
the attribute, and so changed the Pair. The attribute now lets go of its old
container first (Iter::Able). A bind that is refused
(`has Int $.n; $!n := "s"`) leaves the attribute bound as it was.

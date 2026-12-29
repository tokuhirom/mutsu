# `my %h = @a.map({ $_ => 1 })` runs in compiled bodies

A hot method or sub that fills a hash this way left its compiled body at the
block. When the key and the value are computed from the element, constants and
the method's own variables, the body now makes the Pairs and the hash itself,
with no closure and no `Seq`. A body whose value is a Pair (`method p($k) {
$k => 1 }`) is compiled as well.

Calls that follow each other, as in `@a.grep({ $_ > 1 }).map({ $_ * 2 }).sum`,
run there too, up to four in a row; one alone already did.

# `.raku` of a `$`-held infinite `Seq.new($iterator)` shows its `$(...)`

`my $s = Seq.new($lazy-iterator); $s.raku` rendered `(0, 1, 2, ...` where
rakudo renders `$((0, 1, 2, ...` (#21614). The consumption guard turns a
lazy `Seq.new($iterator)` that nothing has pulled into a lazy stream before
the method runs (ADR-21132 D3), and that stream did not carry the `$`
itemization of the Seq it stood in for.

The stream now takes the itemization from the Seq handle (`ItemSeq`), the way
a `$s = (1..*).map(...)` list carries it from its assignment. A hash or array
element holding such a Seq renders itemized too. A sigilless binding does not.

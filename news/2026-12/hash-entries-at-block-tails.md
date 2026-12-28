# `%h{$_}` at the end of a block is a direct lookup

A block that ends in an element of a plain Hash (`@w.map({ %h{$_} })`,
`@w.sort({ %h{$_} })`) and a bind to one (`my $x := %h{$k}`) look the entry up
before the steps that are about slices, object hashes, Buffers and user classes.

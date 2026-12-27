# `where {* < 5}` and hash shapes that are no types are refused

As in Rakudo, these are compile-time errors now:

- A `where` block whose value is a WhateverCode, or is decided by one:
  `subset S of Int where {* < 5}`, `my $x where {$_ > 0 and * < 5}`,
  `has $.x where ({* < 5})`. Write `where * < 5` or `where {$_ < 5}`. Only the
  constraint of a parameter was checked, and only a leading `*`.
- A hash shape that is not made of types: `my %h{}`, `my %h{1}`, `my %h{$x}`,
  `my %h{Str,Int}` ("Invalid hash shape; type expected").
- A second shape: `my %h{Str}{Int}`, `my @a[2][3]` ("Multiple shapes not yet
  understood").

`my %h{Int;}` and `my %h{(Int)}` have the key type `Int`. An array with a shape of
no dimension (`my @a[]`) dies with `X::NotEnoughDimensions` when it is made.

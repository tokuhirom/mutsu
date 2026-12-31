use Test;

# A write to `$_` in a block lasts after the block, also when the block
# declares something and has a loop or a `given` with a topic of its own.

plan 15;

{ $_ = 0; { $_++; my class K { }; for 1 { } }; is $_, 1, 'a class and a for' }
{ $_ = 0; { $_ = 4; my enum E <a b>; for 1..2 -> $i { } }; is $_, 4, 'an enum and a pointy for' }
{ $_ = 0; { .=succ; my class K { }; given 7 { } }; is $_, 1, 'a class and a given' }
{ $_ = 0; { $_ = 4; LEAVE { }; for 1 { } }; is $_, 4, 'a LEAVE and a for' }
{ $_ = 0; { s/^/7/; my class K { }; given 1 { default { } } }; is $_, '70', 's/// and given/default' }
{ $_ = 0; { for 1 { }; my class K { }; $_ = 5 }; is $_, 5, 'the write after the loop' }
{ $_ = 0; { my class K { }; for 1..2 { my $x = $_ }; $_ += 3; for 1 { } }; is $_, 3, 'between two loops' }
{ $_ = 0; { my class K { }; if 1 { $_ = 6; for 1 { } } }; is $_, 6, 'in an if' }
{ $_ = 0; { my class K { }; for 1..2 { my $x = $_ }; }; is $_, 0, 'only reads' }
{ $_ = 0; { my class K { }; for my $ = 3 { $_ = 9 } }; is $_, 0, 'a write to the topic of the loop stays there' }
{ $_ = 0; { my class K { }; given (my $ = 3) { $_ = 9 } }; is $_, 0, 'a write to the topic of the given stays there' }
{ $_ = 0; { my class K { }; for 1 { for 1 { } }; $_ = 2 }; is $_, 2, 'nested loops' }
{ $_ = 0; { $_ = 2; my class K { }; (1, 2).map({ $_ }).sink }; is $_, 2, 'a map' }
{ my @r; for 1..2 -> $n { $_ = $n; { $_ += 10; my class K { }; for 1 { } }; @r.push($_) }; is @r, [11, 12], 'in a loop body' }
{ my $_ = 1; my &f = { ; }; { $_ = 3; my class K { }; for 1 { f } }; is $_, 3, 'a `my $_`' }

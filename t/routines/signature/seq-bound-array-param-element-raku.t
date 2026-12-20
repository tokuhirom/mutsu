use Test;

# #22902: an `@` parameter bound to a Seq holds a List; stored as an array
# element it renders bare, like a stored List (rakudo: `[(1,),]`).

plan 6;

sub pushed(@c) { my @y; @y.push: @c; @y }
is pushed((1,).Seq).raku, '[(1,),]', 'push of a Seq-bound @ parameter';
is pushed((1,)).raku, '[(1,),]', 'push of a List-bound @ parameter (unchanged)';

sub assigned(@c) { my @a = (@c,); @a }
is assigned((1, 2).Seq).raku, '[(1, 2),]', 'list assignment of a Seq-bound @ parameter';

my @w;
given (1,).Seq -> @c { @w.push: @c }
is @w.raku, '[(1,),]', 'given <Seq> -> @c';

my @r;
given gather take 1 for 1 -> @c { @r.push: @c }
is @r.raku, '[(1,),]', 'given gather ... for ... -> @c';

is pushed((1,).Seq)[0].raku, '$(1,)', 'the element itself still reads as an item';

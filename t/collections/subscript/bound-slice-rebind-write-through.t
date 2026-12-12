use Test;

# A bound slice (`my @s := @a[1, 2]`) re-bound to another `@` variable
# (`my @t := @s`) still writes a whole-array assignment through its cells,
# from either name and from a routine (#20699). Expected answers are
# rakudo 2026.11's.

plan 7;

my @a = 1..5;
my @s := @a[1, 2];
@s = 8, 9, 10;
is-deeply @a, [1, 8, 9, 4, 5], 'the bound slice writes through';

my @t := @s;
@t = 3, 4;
is-deeply @a, [1, 3, 4, 4, 5], 'the re-bound name writes through';

@s = 5, 6;
is-deeply @a, [1, 5, 6, 4, 5], 'the first name still writes through after the re-bind';

@t[0] = 7;
is-deeply @a, [1, 7, 6, 4, 5], 'an element store through the re-bound name';

sub f { my @u := @s; @u = 6, 7 }
f();
is-deeply @a, [1, 6, 7, 4, 5], 'a re-bind inside a routine writes through';

my %h = a => 1, b => 2;
my @hs := %h<a b>;
my @ht := @hs;
@ht = 5, 6;
is-deeply %h<a b>, (5, 6), 'a re-bound hash slice writes through';

@t = (1,);
is-deeply @a, [1, 1, Any, 4, 5], 'a short RHS stores Any into the rest of the slice';

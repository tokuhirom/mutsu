use Test;

# #25742: an enum key declared in the body of a loop, an `if` or a `when`
# shadows the key of an outer enum. Only two enums of one scope poison it.

plan 17;

my enum G <xx yy>;

my @got;
for ^2 { my enum H (yy => 42); @got.push: yy.Int }
is-deeply @got, [42, 42], 'in a for loop';

@got = ();
my $i = 0;
while $i++ < 2 { my enum H (yy => 43); @got.push: yy.Int }
is-deeply @got, [43, 43], 'in a while loop';

@got = ();
loop (my $j = 0; $j < 2; $j++) { my enum H (yy => 44); @got.push: yy.Int }
is-deeply @got, [44, 44], 'in a loop with three parts';

@got = ();
$i = 0;
repeat { my enum H (yy => 45); @got.push: yy.Int } while $i++ < 1;
is-deeply @got, [45, 45], 'in a repeat loop';

@got = ();
if $i { my enum H (yy => 46); @got.push: yy.Int }
for 0, 1 {
    when 1 { my enum H (yy => 47); @got.push: yy.Int }
    default { @got.push: yy.Int }
}
is-deeply @got, [46, 1, 47], 'in an if and a when';

@got = ();
for ^2 { for ^2 { my enum H (yy => 48); @got.push: yy.Int }; @got.push: yy.Int }
is-deeply @got, [48, 48, 1, 48, 48, 1], 'in a nested loop';

@got = ();
for ^2 { my enum H (yy => 49); next if $_ == 0; @got.push: yy.Int; last }
is-deeply @got, [49], 'with next and last';

@got = ();
for ^2 { enum O (yy => 50); @got.push: yy.Int }
is-deeply @got, [50, 50], 'a package enum in a loop';

is yy.Int, 1, 'the outer key is back after them';

throws-like 'for ^2 { my enum A <kk>; my enum B <kk ll>; say kk.Int }', X::PoisonedAlias,
    'two enums of one loop body still poison it';

# A key declared further on in the block does not take the word from a routine
# or a type, but it does from the key of an outer enum.
{
    sub ff { 8 }
    @got = ();
    { @got.push: ff.Int; my enum H (ff => 42) }
    { @got.push: ff.Int; my enum H (ff => 42); @got.push: ff.Int }
    is-deeply @got, [8, 8, 42], 'a routine read before the declaration';
    my @lazy = gather { take ff.Int; my enum H (ff => 42) };
    is-deeply @lazy, [8], 'and in a gather';
}
@got = ();
if $i { @got.push: yy.Int; my enum H (yy => 42); @got.push: yy.Int }
@got.push: yy.Int;
is-deeply @got, [42, 42, 1], 'an outer key read before the declaration';

class C {
    method q { my enum H (yy => 42); if 1 { my enum I (yy => 43) }; yy.Int }
    method same { my enum H (yy => 42); yy === H::yy }
}
is C.q, 42, 'in a method, after the block of an inner enum';
module M { our sub q { my enum H (yy => 42); if 1 { my enum I (yy => 43) }; yy.Int } }
is M::q(), 42, 'in the routine of a module';
module N { our sub q { C.q, C.same } }
is-deeply N::q().List, (42, True), 'in a method called from a module';
role R { method q { my enum H (yy => 42); if 1 { my enum I (yy => 43) }; yy.Int } }
class D does R { }
is D.q, 42, 'in the method of a role';

use Test;

# A block's `my subset UInt` is not the `UInt` of the code outside the block
# (#24157).

plan 20;

my &before = -> UInt:D $a { $a };
is before(3), 3, 'the block written before it';
sub named(UInt $x) { $x }
{
    my subset UInt of Int where * > 5;
    is (-> UInt:D $u { $u })(7), 7, 'a parameter in the scope';
    dies-ok { (-> UInt:D $u { $u })(3) }, "the subset's where in the scope";
    nok 3 ~~ UInt, 'a smartmatch in the scope';
    sub inner(UInt $x) { $x }
    dies-ok { inner(2) }, 'a sub in the scope';
    my UInt @a = 7, 8;
    dies-ok { @a.push(1) }, 'an array in the scope';
    { nok 3 ~~ UInt, 'a nested block' }
    nok EVAL('3 ~~ UInt'), 'an EVAL in the scope';
}
is before(4), 4, 'the block written before it, after the scope';
is named(2), 2, 'a sub after the scope';
ok 3 ~~ UInt, 'a smartmatch after the scope';
is (my UInt $x = 2), 2, 'a variable after the scope';
is-deeply (my UInt @b = 1, 2), (my UInt @ = 1, 2), 'an array after the scope';
class Holder { has UInt $.x }
is Holder.new(x => 1).x, 1, 'an attribute after the scope';
sub returns-it(--> UInt) { 3 }
is returns-it, 3, 'a return type after the scope';
ok EVAL('3 ~~ UInt'), 'an EVAL after the scope';
is (do given 3 { when UInt { 'u' } }), 'u', 'a when after the scope';

{
    my subset Str of Int;
    is (my Str $n = 4), 4, 'another core name in the scope';
}
is (my Str $s = 'a'), 'a', 'another core name after the scope';
sub own(UInt $x) { my subset UInt of Int where * > 5; $x ~~ UInt }
is-deeply (own(8), own(9)), (True, True), "a routine's own subset";

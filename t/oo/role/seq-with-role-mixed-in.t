use Test;

# A Seq, a list or a hash with a role or a value mixed in is read as the one
# below the mixin.

plan 21;

role R { method extra { 'extra' } }

{
    my $r = (1..3).map({ $_ }) but R;
    is $r.gist, '(1 2 3)', 'gist of a .map with a role';
    is $r.extra, 'extra', '... which has the method of the role';
}
is ((1..3).map({ $_ }) but True).raku, '(1, 2, 3).Seq', 'raku';
is (gather { take 1; take 2 } but True).gist, '(1 2)', 'gist of a gather';
is ([+] (1..3).map({ $_ }) but True), 6, 'a reduction';
{
    my $r = (1..3).map({ $_ }) but True;
    my @a = $r;
    is @a.gist, '[(1 2 3)]', 'stored in an array';
}
{
    my $r = (1..3).map({ $_ }) but True;
    for $r {
        is .elems, 3, 'the topic of a loop';
        is .gist, '(1 2 3)', '... rendered';
    }
}

sub count(*@a, *%h) { @a.elems ~ '/' ~ %h.elems }

is count(|((1, 2) but R)), '2/0', '| of a List with a role';
is count(|([1, 2] but R)), '2/0', '| of an Array';
is count(|((1..3) but R)), '3/0', '| of a Range';
is count(|(%(a => 1) but R)), '0/1', '| of a Hash gives named arguments';
is count(|(\(1, 2, :b) but R)), '2/1', '| of a Capture';
is count(|((1..3).map({ $_ }) but R)), '3/0', '| of a Seq';
is (|((1..*) but R))[^3], (1, 2, 3), '| of an endless Range';
is count(|('a' but R)), '1/0', '| of a string is the string';
is count(|<1>), '1/0', '| of an allomorph is the allomorph';

role WithList { method list { (7, 8, 9) } }
is count(|(5 but WithList)), '3/0', '| calls the list method of the role';
is count(|([1, 2] but WithList)), '2/0', '... but an Array slips its elements';

class C { method list { (1, 2) } }
is count(|(C.new but R)), '2/0', '| calls the list method of the class';
{
    my @l = 1, 2;
    @l does R;
    is count(|@l), '2/0', 'a role applied to the variable';
}

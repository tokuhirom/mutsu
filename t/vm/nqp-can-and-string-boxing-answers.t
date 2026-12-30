use nqp;
use Test;

# `nqp::can` asked again for the same class, and the string ops that share
# their operand.
class A { method m { 1 } }
class B is A { method n { 2 } }
my $a = A.new;
my $b = B.new;
is (nqp::can($a, 'm') for ^3).join(','), '1,1,1', 'a method';
is (nqp::can($a, 'n') for ^3).join(','), '0,0,0', 'no such method';
is (nqp::can($b, 'm') for ^2).join(','), '1,1', 'an inherited method';
is (nqp::can(A, 'm') for ^2).join(','), '1,1', 'a type object';
is (nqp::can(1, 'chars') for ^2).join(','), '1,1', 'a built-in value';
is nqp::can(1, 'nosuch'), 0, 'a built-in value without it';
{
    my $before = nqp::can($a, 'late');
    A.^add_method('late', method { 3 });
    is $before ~ nqp::can($a, 'late') ~ nqp::can($b, 'late'), '011', 'a method added later';
}
{
    my $r = A.new;
    my $before = nqp::can($r, 'from-role');
    $r does role { method from-role { 4 } };
    is $before ~ nqp::can($r, 'from-role') ~ nqp::can($a, 'from-role'), '010', 'a role mixed into one object';
}
{
    my str $s = 'abc';
    my $boxed = nqp::p6box_s($s);
    is $boxed ~ $boxed.^name, 'abcStr', 'p6box_s';
    $s = 'xyz';
    is $boxed, 'abc', 'the boxed string is its own';
    my $l := nqp::list_s('one', 'two');
    my $first = nqp::atpos_s($l, 0);
    nqp::bindpos_s($l, 0, 'changed');
    is $first ~ nqp::atpos_s($l, 0), 'onechanged', 'atpos_s';
    nqp::push_s($l, $s);
    is nqp::pop_s($l) ~ nqp::shift_s($l), 'xyzchanged', 'pop_s and shift_s';
    is nqp::unbox_s('boxed'), 'boxed', 'unbox_s';
    is nqp::unbox_s(<42>) ~ nqp::unbox_s(<42>).^name, '42Str', 'unbox_s of an allomorph';
    is nqp::unbox_s('q' but True).^name, 'Str', 'unbox_s of a mixin';
    is nqp::box_s('bx', Str) ~ nqp::box_s('bx', Str).^name, 'bxStr', 'box_s';
    class S is Str { }
    is nqp::box_s('sub', S).^name, 'S', 'box_s into a subclass';
}

done-testing;

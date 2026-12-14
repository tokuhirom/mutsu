use Test;

# A builtin operator's routine value passed as a comparator (`&[cmp]`, the
# default `&by` of many module methods) runs the operator body directly when
# nothing overrides the operator.

plan 12;

my @l = (^50).reverse.List;

is @l.min(&[cmp]), 0, 'min with &[cmp]';
is @l.max(&[cmp]), 49, 'max with &[cmp]';
is @l.Seq.min(&[cmp]), 0, 'Seq.min with &[cmp]';
is <b c a>.min(&[cmp]), 'a', 'min of strings with &[cmp]';
is <b c a>.max(&[leg]), 'c', 'max with &[leg]';
is (3, 1, 2).min(&[<=>]), 1, 'min with &[<=>]';

my &c = &[cmp];
is c(1, 2), Less, 'stored &[cmp] value called directly';
is &[cmp](<a b>, <a c>), Less, '&[cmp] on lists';
is &[cmp](2, any(1, 3)).raku, any(More, Less).raku, 'a Junction operand autothreads';

class C {
    method lo(@a, &by = &[cmp]) { @a.min(&by) }
}
is C.lo((5, 3, 9)), 3, '&[cmp] default of a method parameter';

{
    my class P { has $.v }
    multi sub infix:<cmp>(P $a, P $b) { $b.v <=> $a.v }
    my @p = (1, 5, 3).map({ P.new(v => $_) });
    is @p.min(&[cmp]).v, 5, 'a user cmp candidate still answers for &[cmp]';
    is (2, 1).min(&[cmp]), 1, 'core candidates still answer next to it';
}

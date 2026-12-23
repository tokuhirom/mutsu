use Test;

# An omitted optional positional whose value is a constant is supplied by the
# call plan. One call site with and without the argument, a default that is
# not a constant, and a `UInt` parameter must all keep their own semantics.

plan 24;

class A { has $.v = 1 }
class M {
    has $.n = 10;
    has @.log;
    method k(Int $n, $k = 2)              { $n * $k }
    method two($a, $b = 3, Str $c = 'z')  { "$a$b$c" }
    method opt($a, $b?)                   { $b.defined ?? "$a$b" !! "$a-" }
    method typed($a, Int $b?)             { $b.raku ~ $b.^name }
    method calc($a, $b = $a + 1)          { "$a,$b" }
    method attr($a, $b = $!n)             { $a + $b }
    method fresh($a, @b = [])             { @b.push($a); @b.elems }
    method store($a, $k = 5)              { @!log.push($a + $k); @!log.elems }
    method named($a, $b = 4, :$c = 1)     { "$a$b$c" }
    method slurp($a, $b = 4, *@r)         { "$a$b" ~ @r.elems }
    method clos($a, $b = 4)               { (^2).map({ $a + $b + $_ }).sum }
    method ro($a, $b = 4)                 { $b = 5 }
    method obj(A:D $a, $b = 7)            { $a.v + $b }
    method u(UInt $n)                     { $n }
    method ud(UInt $n, UInt $m = 1)       { $n + $m }
    multi method mm(Int $a, $b = 1)       { "int$a$b" }
    multi method mm(Str $a, $b = 2)       { "str$a$b" }
    method outer($x)                      { self.k($x) + self.k($x, 3) }
    method loop-u($from)                  { my $t = 0; for $from ..^ $from + 5 -> $i { $t += self.u($i) }; $t }
}
class S is M { method k(Int $n, $k = 9) { "S" ~ callsame } }
my $m = M.new;

is (^200).map({ $_ %% 2 ?? $m.k($_) !! $m.k($_, 1) }).sum, (^200).map({ $_ %% 2 ?? $_ * 2 !! $_ }).sum, 'with and without the argument';
my $t = 0; $t += $m.k($_) for ^300; is $t, 2 * (^300).sum, 'one site, always omitted';
is $m.two(1) ~ $m.two(1, 2) ~ $m.two(1, 2, 'y'), '13z12z12y', 'two defaults, filled from the right position';
is $m.opt(1) ~ $m.opt(1, 2), '1-12', 'an optional without a default';
is $m.typed(1) ~ $m.typed(1, 4), 'IntInt4Int', 'a typed optional';
is $m.calc(1) ~ ';' ~ $m.calc(5) ~ ';' ~ $m.calc(5, 0), '1,2;5,6;5,0', 'a default that reads another parameter';
is $m.attr(1) + $m.attr(1, 1), 13, 'a default that reads an attribute';
is ($m.fresh(1), $m.fresh(2)).join(','), '1,1', 'a fresh container per call';
$m.store($_) for ^3; is $m.log.join(','), '5,6,7', 'a body that stores';
is $m.named(1) ~ $m.named(1, :c(9)) ~ $m.named(:c(8), 1) ~ $m.named(1, 2, :c(3)), '141149148123', 'beside a named parameter';
is $m.slurp(1) ~ $m.slurp(1, 2, 3, 4), '140122', 'beside a slurpy';
is $m.clos(1), 11, 'read from a closure';
dies-ok { $m.ro(1) }, 'the filled parameter is readonly';
is $m.obj(A.new) + $m.obj(A.new, 1), 10, 'after a class parameter';
is $m.mm(1) ~ $m.mm('a') ~ $m.mm(1, 5), 'int11stra2int15', 'multi candidates';
is $m.outer(2), 10, 'called from a method, many arities';
is (^200).map({ $m.outer($_) }).sum, 5 * (^200).sum, 'the same, hot';
is S.new.k(2), 'S4', 'callsame passes only the given argument';

is (^300).map({ $m.u($_) }).sum, (^300).sum, 'UInt, hot';
throws-like { $m.u(-1) }, X::TypeCheck::Binding::Parameter, 'UInt refuses a negative at once';
{
    my @got;
    for ^300 -> $i { @got.push: (try $m.u(250 - $i)) // 'no' }
    is @got.grep('no').elems, 49, 'UInt refuses each negative of a hot site';
}
is $m.ud(3) + $m.ud(3, 4), 11, 'UInt with a UInt default';
$m.loop-u($_) for ^300;
is $m.loop-u(3), 25, 'UInt called from a hot loop';
dies-ok { $m.loop-u(-3) }, 'and still refuses a negative there';

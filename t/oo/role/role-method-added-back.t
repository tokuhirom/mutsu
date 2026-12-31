use Test;
use OO::Monitors;

# A metaclass that adds a composed method back (`monitor` wraps every method of
# its class) keeps it a method of its role: it sees the role's parameters.

plan 14;

role P[::T, $p] {
    method nm { T.^name ~ $p }
    method blk { (1..2).map({ T.^name ~ $p }).join }
    method mk { T.new }
    method in($x) { $x ~~ T }
    method typed(T $x) { "typed $p" }
    method later { my $s = supply { emit T.^name }; $s.list.join }
    multi method w(Int) { "i$p" }
    multi method w(Str) { "s$p" }
}
class SD { has $.c = 0 }

monitor M does P[SD, 'm'] {
    my $n = 'cls';
    has %!db;
    method cn { $n }
    method save(Str $s, SD $data) { %!db{$s} = $data; %!db{$s}.c }
}

my $m = M.new;
is $m.nm, 'SDm', 'both parameters';
is $m.blk, 'SDmSDm', 'in a block of the method';
isa-ok $m.mk, SD, 'the type parameter makes an object';
ok $m.in(SD.new), 'a smartmatch with the type parameter';
nok $m.in(1), 'which another type fails';
is $m.typed(SD.new), 'typed m', 'a parameter of that type';
is $m.later, 'SD', 'in a supply block';
is $m.w(1) ~ $m.w('a'), 'imsm', 'multi methods';
is $m.cn, 'cls', "the class's own method reads the variable of the class";
is $m.save('a', SD.new(:c(5))), 5, 'an attribute of the monitor';

class A does P[SD, 'a'] { my $n = 'cls'; method cn { $n } }
A.^add_method('nm2', A.^find_method('nm'));
A.^add_method('cn2', A.^find_method('cn'));
is A.new.nm2, 'SDa', 'a role method added under a second name';
is A.new.cn2, 'cls', 'a method of the class added under a second name';

monitor N does P[Int, 'n'] { }
is N.new.nm ~ M.new.nm, 'IntnSDm', 'two monitors of one role';
{
    my %seen;
    for ^300 { %seen{$m.nm ~ $m.cn}++ }
    is-deeply %seen, %('SDmcls' => 300), 'the same answers when the methods are hot';
}

use Test;

# A method with an explicit named slurpy.

plan 48;

class A {
    has $.log;
    method all(*%o) { %o.sort.map({ .key ~ '=' ~ (.value // 'undef') }).join(',') }
    method count(*%o) { +%o }
    method some(:$a, *%o) { ($a // 'none') ~ '|' ~ %o.keys.sort.join(',') }
    method pos($x, *%o) { "$x|" ~ %o.keys.sort.join(',') }
    method opt($x = 7, :$n = 2, *%o) { "$x|$n|" ~ %o.keys.sort.join(',') }
    method comp($x, :$n = $x + 1, *%o) { "$x|$n|" ~ %o.keys.sort.join(',') }
    method store(*%o) { %o<k> = 9; %o<k> }
    method new-key(*%o) { %o<z> = 9; %o.keys.sort.join(',') }
    method assign(*%o) { %o = x => 1; %o.keys.join(',') }
    method pass(*%o) { self.all(|%o) }
    method keep(*%o) { %o }
    method clos(*%o) { my &f = { %o<k> }; f() }
    method type(*%o) { %o.^name ~ %o.WHAT.gist }
    method lst(*@p, *%o) { "@p[]|" ~ %o.keys.sort.join(',') }
    method rec($n, *%o) { $n ?? self.rec($n - 1, |%o, |%("k$n" => 1)) !! +%o }
}
class B is A {
    method all(*%o) { 'B:' ~ callsame }
    method count(*%o) { nextwith(|%o, :extra) }
}

my $o = A.new;
my $b = B.new;
for 1..2 {
    is $o.all, '', 'nothing';
    is $o.all(:x, :!y, z => 3), 'x=True,y=False,z=3', 'three';
    is $o.count(:x, :x(2)), 1, 'one key twice';
    is $o.some(:a(1), :b, :c), '1|b,c', 'beside a named parameter';
    is $o.some(:b), 'none|b', 'which is omitted';
    is $o.pos(5, :b), '5|b', 'after a positional';
    is $o.opt(:b), '7|2|b', 'after constant defaults';
    is $o.comp(1, :b), '1|2|b', 'after a computed default';
    is $o.comp(1, :b, :n(5)), '1|5|b', 'which is given';
    my $v = 1;
    is $o.store(k => $v), 9, 'a store into an element';
    is $v, 9, 'reaches the variable it came from';
    is $o.new-key(:a), 'a,z', 'a new key';
    is $o.assign(:a), 'x', 'an assignment of the hash';
    is $o.pass(:a(1), :b(2)), 'a=1,b=2', 'passed on';
    my %h = p => 1, q => 2;
    is $o.all(|%h), 'p=1,q=2', 'a slip';
    my %kept = $o.keep(|%h);
    %kept<p> = 5;
    is %h<p>, 1, 'does not alias the hash';
    is $o.clos(:k(4)), 4, 'read by a closure';
    is $o.type(:k), 'Hash(Hash)', 'its type';
    is $o.lst(1, 2, :k), '1 2|k', 'beside a list slurpy';
    is $o.rec(3), 3, 'in a recursion';
    is $b.all(:x), 'B:x=True', 'callsame passes it on';
    is $b.count(:x), 2, 'nextwith changes it';
    dies-ok { $o.pos(:b) }, 'a missing positional';
    dies-ok { $o.pos(1, 2, :b) }, 'one too many';
}

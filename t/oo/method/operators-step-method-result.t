use v6;
use Test;

# `++` and `--` on a method call that answers a value without a container.

plan 12;

my class A { has $.x = 1; has $.y is rw = 1; method m { 3 } }

for 'A.new.x++' => { A.new.x++ }, 'A.m++' => { A.m++ }, '++A.m' => { ++A.m },
    '.max--' => { [3, 1].max-- }, '.chars++' => { "abc".chars++ },
    '.succ++' => { 3.succ++ }, '.elems++' => { my %h = a => 1; %h.elems++ } {
    throws-like .value, X::Multi::NoMatch, .key, message => /'require mutable arguments'/;
}

{ my $a = A.new; $a.y++; is $a.y, 2, 'an `is rw` accessor steps'; }
{ my @a = 3, 1; @a.head++; is-deeply @a, [4, 1], 'an element'; }
throws-like { "abc".uc = "x" }, X::Assignment::RO, 'an assignment is refused as one';
throws-like { A.new.x = 2 }, X::Assignment::RO, 'also to an accessor';
throws-like { A.m += 2 }, X::Assignment::RO, 'and `+=`';

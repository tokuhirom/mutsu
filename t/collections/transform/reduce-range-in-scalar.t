use v6;
use Test;

plan 6;

# A Range in a `$` is one operand of a reduction.
my $range = 1..3;
is-deeply ([+] $range), 3, '[+] $range counts the elements';
is-deeply ([*] $range), 3, '[*] $range too';
is-deeply ([~] $range), '123', '[~] $range joins the elements';
is-deeply ([+] 1..3), 6, '[+] of a bare Range adds the elements';

my class I is Int { method succ { nextsame }; method floor { callsame } }
is I.new(4).succ, 5, 'nextsame reaches Int.succ with the value';
is I.new(4).floor, 4, 'callsame reaches Int.floor';

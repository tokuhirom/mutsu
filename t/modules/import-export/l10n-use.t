use v6;
use lib 't/lib';
use Test;
use L10N::Testish;

# A generated L10N module registers its slang from EXPORT by calling
# `$*LANG.define_slang`; it does not need to use Slangify itself.
plan 16;

is (1 both 1), 1, 'a localized logical infix is parsed';
is (6 quotient 3), 2, 'a localized multiplicative infix is parsed';
is (1 same 1), True, 'a localized comparison infix is parsed';
is (3 times 2), '33', 'a localized replication infix is parsed';
ok current.defined, 'a localized now term is parsed';
ok clock.defined, 'a localized time term is parsed';
ok chance >= 0, 'a localized rand term is parsed';
is 'abc'.length, 3, 'a core alias is applied to a method name';

sub accepts-in(:$in) { $in }
is accepts-in(:inside(7)), 7, 'a localized named argument is canonicalized';
is ('a a' ~~ m:globalized/a/).elems, 2,
    'a localized regex adverb is canonicalized';
is q:worded<a b>.List, ('a', 'b'),
    'a localized quote adverb is canonicalized';
mine @values = <x>;
is (@values[0]:kvp).elems, 2,
    'a localized postcircumfix adverb is canonicalized';

klass Cell { has $.v is writable; }
mine $cell = Cell.new(v => 1);
$cell.v = 5;
is $cell.v, 5, 'a localized attribute trait (trait-is2ast) is canonicalized';

# A localized statement modifier right behind `last`, `next` and `return` is
# no value of theirs.
mine @seen;
for 1..5 { next iffish $_ == 2; last iffish $_ == 4; @seen.push($_) }
is @seen, (1, 3), 'a localized modifier after next and last';
subby early($v) { return iffish $v; 'late' }
is early(0), 'late', 'a localized modifier after return, false';
is early(1).defined, False, 'a localized modifier after return, true';

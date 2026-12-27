# A call of a method with `*@args` is answered from its call site's memo like
# any other: the memo must notice every call it does not fit.
use Test;

plan 20;

class F {
    has $.last;
    has @.seen;
    method count(*@args) { @args.elems }
    method lead($a, *@rest) { "$a/{@rest.join(',')}" }
    method named(*@args, :$by = 1) { @args.sum * $by }
    method keep(*@args) { @!seen = @args; $!last = @args[0]; @args.elems }
    method change(*@args) { @args[0] = 9; @args.push(1); @args.elems }
    method raw(*@args) { @args[0].WHAT.^name }
}
class G is F { method count(*@args) { -@args.elems } }

my $f = F.new;
my @p = 1, 2;
my @many = @p, 5, [1, 2, 3], 'x', (1, 2, 3), 1..4, (1, (2, 3)), $@p, {:a}, [];
is @many.map({ $f.count($_) }).join(' '), '1 1 1 1 1 1 1 1 1 1', 'one call site, items of an array';

sub all(\v) { my $n; for ^30 { $n = $f.count(v) }; $n }
is all(@p), 2, 'an array';
is all(5), 1, 'an integer after it';
is all((1, 2, 3)), 3, 'a list';
is all(1..4), 4, 'a range';
is all((1, (2, 3))), 3, 'a nested list';
is all((1, 2, 3).map(* + 1)), 3, 'a Seq';
is all([[1, 2], [3, 4]]), 2, 'an array of arrays';
is all([]), 0, 'an empty array';

my $n = 0;
for ^30 { $n += $f.count(@p); @p.push(0) if $_ == 15 }
is $n, 16 * 2 + 14 * 3, 'an array that grows between the calls';
@p.pop;

is (F.new, G.new, F.new).map({ $_.count(@p) }).join(' '), '2 -2 2', 'receivers of two classes';
is (^3).map({ $f.lead(1) }).tail, '1/', 'no surplus argument';
is (^30).map({ $f.lead(1, @p) }).tail, '1/1,2', 'surplus ones after a parameter';
is (^30).map({ $f.named(@p, :by($_)) }).tail, 87, 'a named argument';
is (^30).map({ $f.named(@p) }).tail, 3, 'its default';

for ^30 { $f.change(@p) }
is-deeply @p, [1, 2], 'the caller keeps its array';
for ^30 { $f.keep(@p) }
@p[0] = 7;
is $f.last, 1, 'a kept element is a copy';
is $f.seen.join(','), '1,2', 'so is a kept array';
@p[0] = 1;

is (1, 'a', 2.5, 1e0).map({ $f.raw($_) }).join(' '), 'Int Str Rat Num', 'arguments of other types';
dies-ok { for 1, 2 { $f.lead() } }, 'a call without the required argument';

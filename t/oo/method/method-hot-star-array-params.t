use v6;
use Test;

# Methods with a `*@args`, called often enough to run compiled: what the
# parameter holds, its identity across a stop of the compiled body, named and
# leading parameters beside it, and dispatch.

plan 29;

sub hot(&code, $times = 400) {
    my $last;
    $last = code() for ^$times;
    $last;
}

class S {
    has $.kept is rw;
    has @.log;
    has $.n = 0;
    method count(*@a)               { @a.elems }
    method all(*@a)                 { @a }
    method lead($x, *@a)            { $x ~ '|' ~ @a.join(',') }
    method opt($x = 'd', *@a)       { $x ~ '|' ~ @a.join(',') }
    method named(*@a, :$k = 'none') { @a.join(',') ~ '/' ~ $k }
    method typed(*@a, Int :$k = 3)  { @a.elems + $k }
    method keep(*@a)                { $!kept = @a; $!n = $!n + 1; @a.push(9); $!kept.elems }
    method grow(*@a)                { @a.push('x'); @a.join }
    method elem(*@a)                { @a[0] = 5; @a[0] }
    method whole(*@a)               { @a = 7, 8; @a.join }
    method first(*@a)               { @a[0] }
    method fall(*@a)                { $!n = $!n + 1; my %h = @a.map({ $_ => 1 }); %h.elems }
    method over(*@a)                { 'base ' ~ @a.elems }
    method tried(*@a)               { my $r = 0; try { $r = @a[0] + 1 }; $r }
    method twice(*@a)               { self.count(@a) + self.count(|@a, 1) }
}
class T is S {
    method over(*@a) { 'sub ' ~ callsame }
}

my $s = S.new;
my @v = 1, 2, 3;

is hot({ $s.count(1, 2) }), 2, 'two arguments';
is $s.count, 0, 'none';
is hot({ $s.count(@v) }), 3, 'an array is flattened';
is hot({ $s.count(@v, 4, @v) }), 7, 'among other arguments';
is hot({ $s.count($(1, 2), 3) }), 2, 'an itemized list is one element';
is hot({ $s.count((1, (2, 3)), 4) }), 4, 'nested lists are flattened';
is hot({ $s.count(1..5) }), 5, 'a Range';
is hot({ $s.count((1..5).map(* + 1)) }), 5, 'a Seq';
is hot({ $s.all(1, 2).^name }), 'Array', 'the parameter is an Array';

is hot({ $s.lead('a', 1, 2) }), 'a|1,2', 'after a leading parameter';
is $s.lead('a'), 'a|', 'with nothing left for it';
is hot({ $s.opt() }), 'd|', 'an omitted optional parameter before it';
is hot({ $s.opt('e', 1) }), 'e|1', 'and a passed one';
dies-ok { $s.lead() }, 'a missing required parameter';

is hot({ $s.named(1, 2, k => 'v') }), '1,2/v', 'a named argument after';
is hot({ $s.named(:k<w>, 1, @v) }), '1,1,2,3/w', 'and before';
is hot({ $s.named(1) }), '1/none', 'and omitted';
is hot({ $s.typed(1, 2, :k(5)) }), 7, 'a typed one';
dies-ok { $s.typed(1, :k<x>) }, 'of the wrong type';

is hot({ $s.keep(1, 2) }), 3, 'the kept Array is the one the method changes';
is $s.n, 400, 'and every call counted once';
is hot({ $s.grow(@v) }), '123x', 'pushing to it';
is hot({ $s.elem(@v) }) ~ hot({ $s.whole(@v) }), '578', 'storing into it';
is-deeply @v, [1, 2, 3], 'leaves the caller\'s array alone';

is hot({ $s.fall(|<a b a>) }), 2, 'a body that stops part-way';
is $s.n, 800, 'goes on where it stopped';
is hot({ T.new.over(1, @v) }), 'sub base 4', 'callsame passes the arguments';
is hot({ $s.tried('q') }) ~ hot({ $s.tried(4) }), '05', 'try';
is hot({ $s.twice(1, 2) }), 5, 'compiled callers';

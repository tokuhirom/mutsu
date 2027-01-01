use Test;

# #26048: behind the last user candidate of a subscript operator is the
# built-in one.

plan 32;

class H does Associative {
    has %.d = a => 1, b => 2;
    method AT-KEY($k)     { %!d{$k} }
    method EXISTS-KEY($k) { %!d{$k}:exists }
    method DELETE-KEY($k) { %!d{$k}:delete }
}
{
    multi postcircumfix:<{ }>(H:D \h, \key, *%a) is raw is default {
        return 'mine' if %a<mine>;
        nextsame
    }
    my $h = H.new;
    is $h<a>, 1, 'nextsame in a plain subscript';
    is-deeply $h<a b>, (1, 2), '... of two keys';
    is $h<a>:mine, 'mine', 'an adverb of its own';
    is-deeply ($h<a>:p), (a => 1), ':p';
    is-deeply ($h<a b>:kv), ('a', 1, 'b', 2), ':kv of two keys';
    is-deeply ($h<a z>:k), ('a',), ':k leaves a missing key out';
    is-deeply ($h<z>:v), (), ':v of a missing key';
    is-deeply ($h<z>:!p), (z => Any), ':!p keeps it';
    is ($h<a>:exists), True, ':exists';
    is ($h<a>:!exists), False, ':!exists';
    is-deeply ($h<a z>:exists), (True, False), ':exists of two keys';
    is-deeply ($h<a>:delete:p), (a => 1), ':delete:p';
    is ($h<a>:exists), False, '... deleted it';
    is ($h<b>:delete), 2, ':delete';
}
{
    multi postcircumfix:<{ }>(H:D \h, \key, *%a) is raw is default {
        '[' ~ callsame() ~ ']'
    }
    is H.new<a>, '[1]', 'callsame';
}
{
    multi postcircumfix:<{ }>(H:D \h, \key, *%a) is raw is default {
        callwith(h, 'b', |%a)
    }
    is H.new<a>, 2, 'callwith another key';
    is-deeply (H.new<a>:p), (b => 2), '... and the adverb';
}
{
    multi postcircumfix:<{ }>(H:D \h, \key, *%a) is raw is default {
        my &next = nextcallee;
        'n' ~ next(h, key)
    }
    is H.new<a>, 'n1', 'nextcallee';
}

class P does Positional {
    method AT-POS($i)     { "v$i" }
    method EXISTS-POS($i) { $i < 3 }
    method elems          { 3 }
}
{
    multi postcircumfix:<[ ]>(P:D \p, \i, *%a) is raw is default { nextsame }
    my $p = P.new;
    is $p[1], 'v1', 'an index';
    is-deeply $p[0, 1], ('v0', 'v1'), 'two indices';
    is $p[*-1], 'v2', 'an index from the end';
    is-deeply ($p[1]:p), (1 => 'v1'), 'an index with :p';
}

class Logged does Associative {
    has @.log;
    method AT-KEY($k)         { "v$k" }
    method ASSIGN-KEY($k, \v) { @!log.push("$k=" ~ v); v }
}
{
    my $seen = 0;
    multi postcircumfix:<{ }>(Logged:D \s, \key, Mu \v, *%a) is raw is default {
        $seen++;
        nextsame
    }
    my $s = Logged.new;
    $s<a> = 3;
    is $seen, 1, 'an assignment form with a slurpy hash is asked';
    is-deeply $s.log, ['a=3'], '... and nextsame stores';
}

# Called by name, the built-in answers as the syntax does.
my @a = 1, 2, 3;
is-deeply postcircumfix:<[ ]>(@a, 9, :p), (), 'by name: a missing index with :p';
is-deeply postcircumfix:<[ ]>(@a, (0, 7), :exists), (True, False), 'by name: :exists of two';

{
    multi prefix:<->(Str:D $a) is default { my &next = nextcallee; 's' ~ next($a) }
    is -'1', 's-1', 'nextcallee of a prefix operator';
}
{
    multi postfix:<++>(Str:D $a) is default { nextsame }
    my $s = 'a';
    is $s++, 'a', 'nextsame of a postfix operator';
}
{
    multi infix:<+>(Str:D $a, Str:D $b) is default { callsame; callsame }
    nok ('1' + '2').defined, 'the built-in candidate is the last one';
}

# A candidate that a block imports takes its own adverb too.
{
    use lib $*PROGRAM.parent(3).child('lib');
    use SubscriptWithAdverb;
    is SubscriptWithAdverb::H.new<a>:all, 'all', 'an adverb of an imported candidate';
}

# An adverb the built-in candidates do not take: there is no next candidate.
{
    my @a = 1, 2;
    multi sub postcircumfix:<[ ]>(\h, Int:D $k, :$flag!) { nextsame }
    nok (@a[1]:flag).defined, 'nextsame with an adverb of its own';
}
{
    my @a = 1, 2;
    multi sub postcircumfix:<[ ]>(\h, Int:D $k, :$last!) { lastcall; callsame }
    nok (@a[1]:last).defined, 'lastcall leaves no candidate';
}

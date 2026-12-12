use Test;

plan 6;

# A subscript assignment (`$obj[$i] = $v`) is intercepted only by a
# `postcircumfix:<[ ]>` / `postcircumfix:<{ }>` candidate that takes the
# assigned value in a positional parameter of its own. A slurpy candidate (the
# shape of upstream NativeCall's `postcircumfix:<[ ]>(CArray:D \array, *@pos)`)
# is outranked by CORE's assignment form, which stores through ASSIGN-POS.

class Slurped {
    has @.a;
    has @.log;
    method ASSIGN-POS($i, \v) { @!log.push: 'ASSIGN-POS'; @!a[$i] = v }
    method AT-POS($i) { @!a[$i] }
}
multi sub postcircumfix:<[ ]>(Slurped:D \a, *@pos) is raw {
    a.log.push: 'slurpy';
    @pos.map: { a.AT-POS($_) }
}

my $s = Slurped.new;
$s[0] = 5;
is-deeply $s.a, [5], 'the assignment stores through ASSIGN-POS';
ok $s.log.grep('ASSIGN-POS'), 'ASSIGN-POS ran';

class Explicit { has @.a }
multi sub postcircumfix:<[ ]>(Explicit:D \a, $i, \v) {
    a.a[$i] = "via-candidate:" ~ v;
}
my $e = Explicit.new;
$e[1] = 'x';
is $e.a[1], 'via-candidate:x', 'a three-positional candidate intercepts the assignment';

class Keyed {
    has %.h;
    method ASSIGN-KEY($k, \v) { %!h{$k} = v ~ '!' }
}
multi sub postcircumfix:<{ }>(Keyed:D \a, *@keys) is raw { @keys.map: { a.h{$_} } }
my $k = Keyed.new;
$k<x> = 'y';
is $k.h<x>, 'y!', 'a slurpy postcircumfix:<{ }> leaves the assignment to ASSIGN-KEY';

# A lexically scoped assignment form applies inside its block only.
class Scoped { has @.a; method ASSIGN-POS($i, \v) { @!a[$i] = v } }
my $l = Scoped.new;
{
    my multi sub postcircumfix:<[ ]>(Scoped:D \a, $i, \v) { a.a[$i] = v * 10 }
    $l[0] = 2;
}
$l[1] = 3;
is $l.a[0], 20, 'a lexical assignment form intercepts a store in its scope';
is $l.a[1], 3, 'outside its scope ASSIGN-POS stores';

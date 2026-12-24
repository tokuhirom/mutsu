use Test;

# A value a sub-signature cannot take: the message names the routine and every
# parameter on the way down, as Rakudo's does (#23638).

plan 18;

sub message(&code) { try code(); $! ?? $!.message !! 'no error' }

sub few($x ($a, $b)) { }
is message({ few((1,)) }),
    "Too few positionals passed to 'few'; expected 2 arguments but got 1 in sub-signature or parameter \$x",
    'a parameter with a name';
is message({ few((1, 2, 3)) }),
    "Too many positionals passed to 'few'; expected 2 arguments but got 3 in sub-signature or parameter \$x",
    'too many of them';

sub list(@x ($a, $b)) { }
is message({ list([1]) }),
    "Too few positionals passed to 'list'; expected 2 arguments but got 1 in sub-signature or parameter \@x",
    'an array parameter';

sub anon(($a, $b)) { }
is message({ anon((1,)) }),
    "Too few positionals passed to 'anon'; expected 2 arguments but got 1 in sub-signature",
    'a parameter without one';

sub nested($x ($a, $y ($b, $c))) { }
is message({ nested((1, (2,))) }),
    "Too few positionals passed to 'nested'; expected 2 arguments but got 1 in sub-signature or parameter \$y in sub-signature or parameter \$x",
    'a nested one names both levels';

sub outer-anon(($a, $y ($b, $c))) { }
is message({ outer-anon((1, (2,))) }),
    "Too few positionals passed to 'outer-anon'; expected 2 arguments but got 1 in sub-signature or parameter \$y in sub-signature",
    'a named one inside one without a name';

sub key($x (:$k!)) { }
is message({ key({ :1j }) }),
    "Required named argument 'k' not passed in sub-signature or parameter \$x",
    'a required key';

class C { method m($x ($a, $b)) { } }
is message({ C.new.m((1,)) }),
    "Too few positionals passed to 'm'; expected 2 arguments but got 1 in sub-signature or parameter \$x",
    'a method';

my $block = -> $x ($a, $b) { };
is message({ $block((1,)) }),
    "Too few positionals passed to '<anon>'; expected 2 arguments but got 1 in sub-signature or parameter \$x",
    'a pointy block';

# `|` and `\` directly before a sigil or a bracket.
for 'sub f(|($a, $b)) { }'  => '($a, $b)',
    'sub f(|[$a, $b]) { }'  => '[$a, $b]',
    'sub f(\($a)) { }'      => '($a)',
    'sub f(|@a) { }'        => '@a',
    'sub f(\$x) { }'        => '$x',
    'my $b = -> |($a) { }'  => '($a)' -> (:key($code), :value($refused)) {
    throws-like $code, X::Comp::AdHoc,
        message => /{ "Obsolete use of | or \\ with sigil on param $refused" }/, $code;
}

lives-ok { EVAL 'sub f(| ($a, $b)) { $a + $b }; f(1, 2) == 3 or die' }, 'a space makes it a capture';

is (-> \x ($a, $b) { "{x.raku} $a $b" })((1, 2)), '(1, 2) 1 2', 'a raw parameter of a pointy block unpacks';

try EVAL 'sub g($a) { }' ~ "\n" ~ 'sub f($a, \@b, $c) { }';
is $!.line, 2, 'the error of a marked sigil has its line';

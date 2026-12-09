use v6;
use Test;

# A BEGIN reaches a scalar typed by a class the parse composed, a package of
# the unit or a lexical class of its scope, at parse time (ADR-20414): the
# scalar starts from its typed container, holding the class's type object.

plan 7;

class K { has $.v = 1 }

{
    my K $t;
    BEGIN { $t = K.new(v => 9) }
    is $t.v, 9, 'a block scalar typed by a unit class keeps what its BEGIN stored';
}

sub f {
    my K $x;
    BEGIN { $x = K.new(v => 5) }
    $x
}
is f().v, 5, 'a routine\'s scalar typed by a unit class';

{
    my K $u;
    my $seen;
    BEGIN { $seen = $u.^name }
    is $seen, 'K', 'it holds the type object at BEGIN time';
}

{
    my class L { has $.w = 3 }
    my L $y;
    my $seen;
    BEGIN { $seen = $y.^name }
    is $seen, 'L', 'a scalar typed by a lexical class of its scope';
}

{
    my class K { }
    my K $k;
    my $seen;
    BEGIN { $seen = $k.^name }
    is $seen, 'K', 'a lexical class hides the unit class of its name';
}

throws-like q[sub h { my K $e; BEGIN { $e = 5 } }], Exception,
    'the typed container checks what a BEGIN assigns';

sub reset-int { my Int $v; BEGIN $v = Nil; $v.raku }
is reset-int(), 'Int', 'Nil a BEGIN assigns resets a typed scalar to its type object';

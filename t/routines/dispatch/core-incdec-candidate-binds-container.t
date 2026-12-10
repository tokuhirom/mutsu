use Test;

# A user `multi prefix:<++>` / `postfix:<-->` turns `++$x` into a call; when
# the core candidate wins, the step must land in the operand's own container
# (an `is rw` parameter's caller variable, a sigilless alias, a captured
# outer), exactly as the increment opcode does (ADR-19693 D1). Expected values
# are rakudo 2026.11's.

multi prefix:<++>(Str $x) { "user" }
multi postfix:<-->(Str $x) { "user" }

plan 14;

{
    my $a = 1;
    ++$a;
    is $a, 2, 'a plain local';
}

{
    sub f($x is rw) { ++$x; $x--; ++$x }
    my $r = 1;
    f($r);
    is $r, 2, 'an is rw parameter steps the caller variable';
    f($r);
    is $r, 3, '... on every call';
}

{
    sub g(\t) { ++t }
    my $s = 1;
    g($s);
    g($s);
    is $s, 3, 'a sigilless parameter steps the caller variable';
}

{
    sub h { my $b = 5; my $c = { ++$b; $b-- }; $c(); $b }
    is h(), 5, 'a closure steps a captured outer';
    sub h2 { my $b = 5; my $c = { my $d = { ++$b }; $d(); $d() }; $c(); $b }
    is h2(), 7, 'a nested closure steps a captured outer';
}

{
    our $o = 3;
    sub k { ++$o }
    k;
    is $o, 4, 'an our variable';
}

{
    sub dyn-inc { ++$*dd }
    sub dyn-caller { my $*dd = 1; dyn-inc; dyn-inc; $*dd }
    is dyn-caller(), 3, 'a dynamic variable of the caller';
}

{
    my class C { has $.x = 0; method bump { ++$!x; ++$!x } }
    my $c = C.new;
    $c.bump;
    is $c.x, 2, 'an attribute';
}

{
    sub st { state $st = 0; ++$st }
    st; st;
    is st(), 3, 'a state variable';
}

{
    my int $ni = 5;
    ++$ni;
    is $ni, 6, 'a native int';
}

{
    sub p { my $v = 1; my $q = -> { ++$v }; $q() for ^4; $v }
    is p(), 5, 'a pointy block called in a loop';
}

{
    my $str = "a";
    is ++$str, "user", 'the user candidate still wins for a Str';
    is $str, "a", '... and leaves the variable alone';
}

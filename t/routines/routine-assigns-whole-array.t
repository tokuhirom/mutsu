use Test;
use MONKEY-SEE-NO-EVAL;

# A routine assigns to a whole array or hash of its own.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 16;

sub shows(Str $code, Str $expected) {
    my $got = '';
    {
        my $*OUT = class {
            method print(*@a) { $got ~= @a.join; True }
            method say(*@a) { $got ~= @a.map(*.gist).join ~ "\n"; True }
            method flush { True }
        }
        try EVAL $code;
        $got ~= 'ERR ' ~ $!.message.lines[0] if $!;
    }
    is $got, $expected, $code.trim.substr(1, *-1);
}

shows Q:to/CODE/, "ERR Type check failed for an element of \@y; expected Int but got Int (1)";
    {my Int @I = 1; { my class Int { }; sub f($x) { my Int @y; @y = @$x; 5 }; say f(@I) }}
    CODE

shows Q:to/CODE/, "ERR Type check failed for an element of \@y; expected Int but got Int (1)";
    {my Int @I = 1; { my class Int { }; sub f($x) { my Int @y; @y = @$x; 5 }; say f([1]) }}
    CODE

shows Q:to/CODE/, "ERR Type check failed for an element of \@y; expected Str but got Int (1)";
    {sub f($x) { my Str @y; @y = @$x; 5 }; my Int @i = 1; say f(@i)}
    CODE

shows Q:to/CODE/, "ERR Type check failed for an element of \@y; expected Str but got Int (1)";
    {sub f($x) { my Str @y; @y = @$x; 5 }; f([1])}
    CODE

shows Q:to/CODE/, "ERR Type check failed for an element of \@y; expected Str but got Int (1)";
    {sub f($x) { my Str @y; @y = @$x; 5 }; say f([1])}
    CODE

shows Q:to/CODE/, "ERR Type check failed for an element of \@y; expected Str but got Int (1)";
    {sub f($x) { my Str @y; @y = $x.list; 5 }; say f([1])}
    CODE

shows Q:to/CODE/, "ERR Type check failed for an element of \@y; expected Str but got Int (1)";
    {sub f($x) { my Str @y; @y = 1,2; 5 }; say f([1])}
    CODE

shows Q:to/CODE/, "ERR Type check failed for an element of \@y; expected Str but got Int (1)";
    {sub f($x) { my Str @y; @y = @$x; my $z = 5; $z }; say f([1])}
    CODE

shows Q:to/CODE/, "[1 2]\n";
    {sub f($x) { my @y; my $r := @y; @y = 1,2; $r }; say f(1)}
    CODE

shows Q:to/CODE/, "[[1 2]]\n[1]\n[(1 2)]\n";
    {sub f($x) { my @y; @y = $x; @y }; say f([1,2]); say f(1); say f((1,2))}
    CODE

shows Q:to/CODE/, "ERR Odd number of elements found where hash initializer expected:";
    {sub f($x) { my %y; %y = $x; 5 }; say f(1)}
    CODE

shows Q:to/CODE/, "ERR This type cannot unbox to a native integer: P6opaque, Str";
    {sub f($x) { my int @y; @y = @$x; 5 }; say f(["a"])}
    CODE

shows Q:to/CODE/, "ERR Type check failed for an element of \@y; expected Str but got Int (1)";
    {sub f($x) { my Str @y; @y = 1; @y = "a"; 5 }; say f(1)}
    CODE

shows Q:to/CODE/, "ERR Type check failed for an element of \@y; expected Str but got Int (1)";
    {sub f($x) { if $x { my Str @y; @y = 1,2 }; 5 }; say f(1)}
    CODE

shows Q:to/CODE/, "ERR Type check failed for an element of \@y; expected Str but got Int (1)";
    {sub f($x) { my Str @y; (@y = @$x); 5 }; say f([1])}
    CODE

shows Q:to/CODE/, "ERR Type check failed for an element of \@y; expected Str but got Int (1)";
    {sub f($x) { my Str @y; my $z = (@y = @$x); 5 }; say f([1])}
    CODE

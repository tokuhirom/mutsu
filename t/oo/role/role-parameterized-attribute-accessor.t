use Test;
use MONKEY-SEE-NO-EVAL;

# Attributes of parameterized roles that share a name.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 3;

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
    is $got, $expected, $code.trim;
}

shows Q:to/CODE/, "24\n24\n";
    my role I { }; my role I['a'] does I { has Numeric $.width; method width { $!width //= 24 } }; my class S { }; my $s = S.new but I['a']; say $s.width; say $s.width
    CODE

shows Q:to/CODE/, "24\n24\n";
    my role I { }; my role I['a'] { has Numeric $.width; method width { $!width // 1 } }; my role I['b'] does I { has Numeric $.width; method width { $!width //= 24 } }; my class S { }; my $s = S.new; $s does I['b']; say $s.width; say $s.width
    CODE

shows Q:to/CODE/, "24\n24\n";
    my role I { }; my role I['a'] { has Numeric $.width; method width { $!width // 1 } }; my role I['b'] does I { has Numeric $.width; method width { $!width //= 24 } }; my class S { }; my $s = S.new; $s does I['b' but role { }]; say $s.width; say $s.width
    CODE

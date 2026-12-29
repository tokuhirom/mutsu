use Test;
use MONKEY-SEE-NO-EVAL;

# A loop that takes its elements apart sees the ones pushed meanwhile.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 4;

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

shows Q:to/CODE/, "[[1, 2], [5, 3], [5, 4], [5, 4]]\n";
    my @v; my &e = { @v.push([5, Int]) if @v < 4; @v.elems }; @v.push: [1, Int]; for @v -> @d ($a, $r is rw) { my $x; $r = e() }; say @v.raku
    CODE

shows Q:to/CODE/, "[[1, 7], [5, 7], [5, \"N\"], [5, \"N\"]]\n";
    my @v; my &e = { my $r; { $r = 7; next if @v.elems > 2; CONTROL { when CX::Next { $r = "N" } } }; @v.push([5, Int]) if @v < 4; $r }; @v.push: [1, Int]; for @v -> @d ($a, $r is rw) { $r = e() }; say @v.raku
    CODE

shows Q:to/CODE/, "1555[[1, 2], [5, 6], [5, 6], [5, 6]]\n";
    my @v = [1,2],; sub e { @v.push([5,6]) if @v < 4; @v.elems }; for @v -> @d ($a, $b) { print $a; e() }; say @v.raku
    CODE

shows Q:to/CODE/, "1555[[1, 2], [5, 6], [5, 6], [5, 6]]\n";
    my @v = [1,2],; sub e { @v.push([5,6]) if @v < 4; @v.elems }; for @v -> @d ($a, $b is rw) { print $a; e() }; say @v.raku
    CODE

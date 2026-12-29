use Test;
use MONKEY-SEE-NO-EVAL;

# `+@a` in the choice of a multi candidate.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 2;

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

shows Q:to/CODE/, "ints\nints\nother\nother\nother\nints\n";
    multi f(+@a where .all ~~ Int) { "ints" }; multi f(+@a) { "other" }; say f(1,2); say f([1,2]); say f([1,2],[3]); say f((1,2),(3,4)); say f("a"); say f(<1 2>)
    CODE

shows Q:to/CODE/, "two\nn1\ntwo\nn3\ntwo\nn3\ntwo\nn3\n";
    multi f(+a where { a.elems == 2 }) { "two" }; multi f(+a) { "n" ~ a.elems }; say f(1,2); say f([[1,2],]); say f([1,2,3],[4]); say f((1,2,3)); say f(|(1,2)); my @a = (1,2),(3,4),5; say f(@a); say f(@a,1); say f(@a.Slip)
    CODE

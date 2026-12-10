use Test;

# `<alias=.sym>` in a proto-token candidate captures the candidate's symbol
# under `alias` (#20763).

plan 5;

grammar G {
    token TOP { <d> }
    proto token d {*}
    token d:sym<q> { <option=.sym> . }
}
my $m = G.parse("qa");
ok $m, 'a single candidate with <alias=.sym> matches';
is ~$m<d><option>, 'q', 'the alias captures the symbol';

constant N = "\x1F";
grammar H {
    token TOP { <d> }
    proto token d {*}
    token d:sym(N) { <option=.sym> . ** 4 { make "sym" } }
    token d:sym<other> { $<option>=[.] .+ { make "other" } }
}
is H.parse("\x[1F]abcd")<d>.made, 'sym', 'a length tie goes to the earlier candidate';

grammar K {
    token TOP { <d> }
    proto token d {*}
    token d:sym<other> { $<option>=[.] .+ { make "other" } }
    token d:sym<q> { <option=.sym> . ** 4 { make "sym" } }
}
is K.parse("qabcd")<d>.made, 'other', '<alias=.sym> earns no literal credit';

grammar L {
    token TOP { <d> }
    proto token d {*}
    token d:sym<ab> { <the-sym=.sym> <rest=.sym> }
}
is ~L.parse("abab")<d><rest>, 'ab', 'a dashed alias and a second alias';

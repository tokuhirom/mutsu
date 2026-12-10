use Test;

# #20876: an unquantified `<sym>` in a proto-token candidate earns its literal's
# LTM `litlen` credit, so it wins a length tie against an earlier-declared
# candidate. A written `$<sym>=[...]` alias and a quantified `<sym>+` do not.

plan 6;

grammar V {
    token TOP { <v> }
    proto token v {*}
    token v:sym<cc> { <-[/]>+ { make "cc" } }
    token v:sym<ab> { <sym> { make "ab" } }
}
is V.parse("ab")<v>.made, "ab", '<sym> wins the length tie on litlen';

grammar J {
    token TOP { <d> }
    proto token d {*}
    token d:sym<other> { $<option>=[.] .+ { make "other" } }
    token d:sym<q> { <sym> . ** 4 { make "sym" } }
}
is J.parse("qabcd")<d>.made, "sym", 'a leading <sym> counts before a quantified tail';

grammar D {
    token TOP { <v> }
    proto token v {*}
    token v:sym<cc> { <-[/]>+ { make "cc" } }
    token v:sym<ab> { <.sym> { make "ab" } }
}
is D.parse("ab")<v>.made, "ab", '<.sym> keeps its credit too';

grammar W {
    token TOP { <v> }
    proto token v {*}
    token v:sym<cc> { <-[/]>+ { make "cc" } }
    token v:sym<ab> { <sym>+ { make "ab" } }
}
is W.parse("ab")<v>.made, "cc", 'a quantified <sym>+ earns no credit';

grammar X {
    token TOP { <v> }
    proto token v {*}
    token v:sym<cc> { <-[/]>+ { make "cc" } }
    token v:sym<ab> { $<sym>=[ab] { make "ab" } }
}
is X.parse("ab")<v>.made, "cc", 'a written $<sym>=[...] alias earns no credit';

grammar Y {
    token TOP { <v> }
    proto token v {*}
    token v:sym<cc> { <-[/]>+ { make "cc" } }
    token v:sym<ab> { <alias=.sym> { make "ab" } }
}
is Y.parse("ab")<v>.made, "cc", '<alias=.sym> earns no credit';

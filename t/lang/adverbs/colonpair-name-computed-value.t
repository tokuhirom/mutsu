use lib $?FILE.IO.parent(3).add('lib').Str;
use Test;
use ColonpairComputedEnum;

# A declaration name's `:sym(...)` colon pair whose value the parser cannot
# know (an enum value a module computes) is named when the
# declaration registers: `d:sym(NAWS)` is `d:sym<\x[1F]>` (#20670).

plan 6;

grammar G {
    token TOP { <d> }
    proto token d {*}
    token d:sym(NAWS) { <sym> . }
    token d:sym(ECHO) { <sym> }
}

class Actions {
    method TOP($/) { make $<d>.made }
    method d:sym(NAWS)($/) { make 'naws' }
    method d:sym(ECHO)($/) { make 'echo' }
}

is G.parse("\x[1F]a", :actions(Actions)).made, 'naws', 'a computed Str enum value names a candidate';
is G.parse('ee', :actions(Actions)).made, 'echo', 'another computed enum value';
nok G.parse("NAWSa"), '<sym> matches the value, not the name';

is-deeply Actions.^methods(:local)».name.grep(/':sym'/).sort.List,
    ("d:sym<\x[1F]>", 'd:sym<ee>'),
    'the methods are named by the values';

enum Local ('LA' => 'l' ~ 'a');
class C { method m:sym(LA) { 'la' } }
is C.^lookup('m:sym<la>')(C), 'la', 'a file-local computed enum value';

dies-ok { EVAL 'class D { method m:sym(NOT-DECLARED) { } }' },
    'an undeclared term in the name dies';

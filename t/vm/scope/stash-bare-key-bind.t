use Test;

# A literal bare key bound into a named package's stash (`GLOBAL::{"a"} :=
# 1`, `Foo::<a> := 1`) installs the stash entry `a` itself: it lists as `a`,
# not `$a`, and reads back through the same key, as the run-time-key form
# `Foo::{$k} := 1` does (#20920).

plan 9;

package Foo { }

Foo::{"a"} := 1;
is-deeply Foo::.keys.List, ('a',), 'the bound key lists unsigiled';
is Foo::<a>, 1, 'Foo::<a> reads the bound value';

GLOBAL::{"r20920b"} := 2;
is GLOBAL::<r20920b>, 2, 'GLOBAL::{"k"} := v reads back through GLOBAL::<k>';
is-deeply GLOBAL::.keys.grep(/r20920/).List, ('r20920b',),
    'GLOBAL:: lists the bound key unsigiled';

GLOBAL::<r20920c> := 3;
is GLOBAL::<r20920c>, 3, 'GLOBAL::<k> := v reads back';

my $x = 5;
GLOBAL::<r20920d> := $x;
$x = 6;
is GLOBAL::<r20920d>, 6, 'a bound variable shares its container';

sub reader { GLOBAL::<r20920c> }
is reader(), 3, 'a routine reads the bound entry';

is (GLOBAL::<r20920e> := 7), 7, 'the bind evaluates to the bound value';

module M { our sub f { 1 } }
M::<g> := 5;
is-deeply M::.keys.sort.List, ('&f', 'g'), 'a module stash lists the bound key beside its routine';

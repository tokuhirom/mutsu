use Test;

# The `our` routines of a class are installed when it is compiled, also when
# the code around the class never runs (#23636).

plan 6;

if 0 { class Plain { our sub ff { 42 } } }
is Plain::ff(), 42, 'in a branch not taken';

sub never { class InSub { our sub ff { 43 } } }
is InSub::ff(), 43, 'in a routine never called';

if 0 { class Outer { class Inner { our sub ff { 44 } } } }
is Outer::Inner::ff(), 44, 'in a nested class';

if 0 { class Multi { our proto sub ff(|) {*}; our multi sub ff(Int) { 45 } } }
is Multi::ff(1), 45, 'an `our proto` with its candidates';

if 0 { class Listed { our sub ff { 46 } } }
is-deeply Listed::.keys.List, ('&ff',), 'the stash lists it';

if 1 { class Run { my $n = 5; our sub ff { $n } } }
is Run::ff(), 5, 'a class that runs keeps its own lexicals';

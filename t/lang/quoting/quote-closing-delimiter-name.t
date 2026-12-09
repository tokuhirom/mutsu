use v6;
use Test;

# #20655: a closing bracket is never a quote's opening delimiter (rakudo
# reserves it), so a package named `Q` before one is the bare name,
# even when a later `)` would close such a quote. Every expectation is what
# rakudo prints.

plan 6;

package Q { }

my @o;
@o.push(Q);
@o.push('later');
is @o.map(*.^name).join(','), 'Q,Str', 'Q before ) is the package';

my @p;
BEGIN { @p.push(Q) }
@p.push('later');
is @p.elems, 2, 'and so in a BEGIN followed by a call';

my @l = [Q];
is @l[0].^name, 'Q', 'Q before ] is the package';

my %h = (a => Q);
is %h<a>.^name, 'Q', 'Q before ) in a pair';

is q[a b], 'a b', 'q with a bracket opener still quotes';
is q/x/, 'x', 'q with a slash still quotes';

use Test;

# What a `BEGIN` does to a block's sub (a role mixed in, a wrap) stays on every
# clone of that sub, whatever other blocks declare under the same name (#24456).

plan 14;

{ sub f { 2 }; is f(), 2, 'a sub of the first block' }
{
    my role R { method hi { 3 } }
    sub f { 1 }
    BEGIN { &f does R }
    is &f.^name, 'Sub+{R}', 'a role mixed in by a BEGIN, beside another block with the name';
    is &f.hi, 3, 'its method is there';
    is f(), 1, 'the sub is this block\'s';
}
{ sub f { 4 }; is &f.^name, 'Sub', 'a later block\'s sub has no role' }

sub outer-named { 0 }
{
    my role R { }
    sub outer-named { 1 }
    BEGIN &outer-named does R;
    is &outer-named.^name ~ outer-named(), 'Sub+{R}1', 'over an outer sub of the name';
}
is &outer-named.^name ~ outer-named(), 'Sub0', 'the outer sub is as it was';

{ sub w { 2 }; is w(), 2, 'a sub of the first block' }
{
    sub w { 1 }
    BEGIN { &w.wrap({ 10 + callsame }) }
    is w(), 11, 'a wrap made by a BEGIN, beside another block with the name';
    is &w(), 11, 'and through the code object';
}

{
    sub alone { 1 }
    BEGIN { &alone.wrap({ 10 + callsame }) }
    is alone(), 11, 'a wrap made by a BEGIN in a single block';
    { is alone(), 11, 'called from a nested block' }
}

my @seen;
for 1..2 {
    sub looped { 1 }
    BEGIN { &looped.wrap({ 10 + callsame }) }
    @seen.push: looped();
    &looped.wrap({ 100 + callsame });
    @seen.push: looped();
}
is @seen.join(' '), '11 111 11 111', 'a run-time wrap stays on its own iteration\'s clone';

sub routine {
    my @names;
    { my role R { }; my sub g { 1 }; BEGIN { &g does R }; @names.push: &g.^name;
      &g does role Q { }; @names.push: &g.^name }
    { my sub g { 2 }; @names.push: &g.^name }
    @names.join(' ')
}
routine();
is routine(), 'Sub+{R} Sub+{R}+{Q} Sub', 'a second call of a routine starts from the BEGIN\'s state';

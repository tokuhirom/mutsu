use Test;

# A routine belongs to the block that declares it: the whole block sees it,
# also above its declaration, and nothing outside does.

sub h { 'outer' }
my @seen;

try { @seen.push(h()); sub h { 'try' }; 1 };
{ @seen.push(h()); sub h { 'catch' }; CATCH { default { } } };
if 1 { @seen.push(h()); sub h { 'if-catch' }; CATCH { default { } } };
given 1 { @seen.push(h()); sub h { 'given' } };
given 1 { @seen.push(h()); sub h { 'given-catch' }; CATCH { default { } } };
given 1 { @seen.push(h()); sub h { 'given-leave' }; LEAVE { } };
given 1 { when 1 { @seen.push(h()); sub h { 'when' } } };
given 1 { default { @seen.push(h()); sub h { 'default' } } };
with 1 { @seen.push(h()); sub h { 'with' } };
{ @seen.push(h()); sub h { 'leave' }; LEAVE { } };
if 1 { @seen.push(h()); sub h { 'if-leave' }; LEAVE { } };
is-deeply @seen.List,
    <try catch if-catch given given-catch given-leave when default with leave if-leave>,
    'each block calls its own routine before its declaration';
is h(), 'outer', 'none of them leaks';

is (do { my $x = h(); sub h { 'do' }; LEAVE { }; $x }), 'do', 'a do block with a phaser';
is (do given 5 { when 5 { my $v = h(); sub h { 'do-when' }; $v } }), 'do-when', 'a when of a do given';
sub returns-early { given 5 { when 5 { return h(); sub h { 'returned' } } } }
is returns-early(), 'returned', 'a return above the declaration';

{
    my $said;
    try { sub inner { 'inner' }; CATCH { default { $said = inner() } }; die 'x' };
    is $said, 'inner', 'the CATCH of a try sees its routines';
    { sub inner { 'block' }; CATCH { default { $said = inner() } }; die 'x' };
    is $said, 'block', 'so does the CATCH of a block';
}

{
    # A trait runs at compile time, so it counts in a constant.
    my constant $traits = [];
    multi sub trait_mod:<is>(Sub $s, :$counted!) { $traits.push($s.name) }
    try { sub a is counted { }; 1 };
    given 1 { sub b is counted { } };
    { sub c is counted { }; LEAVE { } };
    is-deeply $traits.List, <a b c>, 'a trait of such a routine is applied once';
}

{
    my @f;
    for 1 .. 2 { when * > 0 { my $x = $_; sub f { $x }; @f.push(&f) } }
    is-deeply @f.map({ .() }).List, (1, 2), 'each run makes a routine of its own';
}

done-testing;

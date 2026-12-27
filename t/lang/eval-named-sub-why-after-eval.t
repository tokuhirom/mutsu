use Test;

plan 9;

my $c = EVAL "#| lead\nsub bar \{ \}; &bar";
is $c.WHY.^name, 'Pod::Block::Declarator', 'a named sub returned by EVAL keeps its WHY';
is $c.WHY.leading, 'lead', '... with the leading doc';
ok $c.WHY === $c.WHY, '... and every .WHY is the same object';

my $d = EVAL "#| lead2\nanon sub \{ \}";
is $d.WHY.leading, 'lead2', 'an anonymous sub keeps its WHY';

sub bar { }
is &bar.WHY.defined, False, 'a same-named sub of the caller is not documented by the EVAL';

# The sub of an EVAL is another routine than the caller's sub of that name.
sub same { 2 }
my $before = &same;
my $inner = EVAL 'sub same { 1 }; &same';
nok $inner === &same, 'the sub of the EVAL is not the sub of the caller';
ok $before === &same, 'and the sub of the caller stays the same object';
is ($inner(), same()), (1, 2), 'each runs its own body';
sub counts { state $n = 0; ++$n }
counts;
EVAL 'sub counts { 9 }; counts';
is counts(), 2, 'and keeps its state variables';

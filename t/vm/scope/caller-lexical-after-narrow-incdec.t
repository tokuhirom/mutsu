use Test;

plan 4;

# A separate captured lexical makes the mainline frame's environment
# observable. EVAL in throws-like must see a slot's latest value by name.
my $unrelated = 42;
my &keep = { $unrelated };
my $x = 1;

throws-like 'die $x', X::AdHoc, payload => '1', 'the initial caller lexical';
$x++;
throws-like 'die $x', X::AdHoc, payload => '2', 'postincrement updates the caller lexical';
--$x;
throws-like 'die $x', X::AdHoc, payload => '1', 'predecrement updates the caller lexical';
is keep(), 42, 'the unrelated closure still sees its captured lexical';

use Test;

# A Pair given as a positional argument stays in the slurpy when a named
# parameter has the name of its key.

plan 14;

sub flat(*@p, :$a) { @p.raku ~ ' ' ~ $a.raku }
is flat('a' => 5), '[:a(5)] Any', 'a quoted key';
is flat((a => 5)), '[:a(5)] Any', 'a parenthesised pair';
is flat((:a(5))), '[:a(5)] Any', 'a parenthesised colon pair';
my $pair = a => 5;
is flat($pair), '[:a(5)] Any', 'a pair in a variable';
is flat(1, 'a' => 5, 2, a => 3), '[1, :a(5), 2] 3', 'beside the named argument';
is flat(a => 3), '[] 3', 'the named argument alone';

sub whole(**@p, :$a) { @p.raku ~ ' ' ~ $a.raku }
is whole('a' => 5, (1, 2)), '[:a(5), (1, 2)] Any', 'a slurpy that does not flatten';
sub one(+@p, :$a) { @p.raku ~ ' ' ~ $a.raku }
is one('a' => 5), '[:a(5)] Any', 'a single-argument slurpy';
sub scalar(*$p, :$a) { $p.raku ~ ' ' ~ $a.raku }
is scalar('a' => 5), ':a(5) Any', 'a slurpy scalar';

class C { method m(*@p, :$a) { @p.raku ~ ' ' ~ $a.raku } }
is C.m('a' => 5), '[:a(5)] Any', 'a method';
my $block = -> *@p, :$a { @p.raku ~ ' ' ~ $a.raku };
is $block('a' => 5), '[:a(5)] Mu', 'a pointy block';

my %named = a => 7;
is flat(|%named), '[] 7', 'a slipped hash gives named arguments';
is flat(|('a' => 5,)), '[:a(5)] Any', 'a slipped list gives positional ones';
sub required(*@p, :$a!) { @p.raku }
dies-ok { required('a' => 5) }, 'the pair does not fill a required named parameter';

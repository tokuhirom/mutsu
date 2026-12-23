use Test;

# The warning about an undefined operand names its variable (#23219).
plan 25;

sub warned(&code) {
    my @lines;
    { code(); CONTROL { when CX::Warn { @lines.push: .message.lines[0]; .resume } } }
    @lines.join('|')
}
sub string($name, $type) { "Use of uninitialized value {$name ?? "$name " !! ''}of type $type in string context." }
sub number($name, $type) { "Use of uninitialized value {$name ?? "$name " !! ''}of type $type in numeric context" }

my $s = Str;
my $t = Int;
is warned({ $s cmp "a" }), string('$s', 'Str'), 'cmp, left';
is warned({ "a" cmp $s }), string('$s', 'Str'), 'cmp, right';
is warned({ $s cmp $t }), string('$s', 'Str') ~ '|' ~ string('$t', 'Int'), 'cmp, both';
is warned({ $s leg "a" }), string('$s', 'Str'), 'leg';
is warned({ $s eq "a" }), string('$s', 'Str'), 'eq';
is warned({ "a" ne $s }), string('$s', 'Str'), 'ne';
is warned({ $s lt "a" }), string('$s', 'Str'), 'lt';
is warned({ "a" ge $s }), string('$s', 'Str'), 'ge';
is warned({ Str cmp "a" }), string('', 'Str'), 'a type object has no name';
is warned({ $s before "a" }), string('', 'Str'), 'before does not name it';
is warned({ (a => Int) cmp (a => 1) }), string('', 'Int'), 'cmp of a Pair value';
is warned({ (a => 1) cmp (b => Int) }), '', 'a Pair decided by its key';
is ((a => Int) cmp (a => 1)), Less, 'the order of two Pairs';

is warned({ abs($s) }), number('$s', 'Str'), 'abs';
is warned({ sqrt($s) }), number('$s', 'Str'), 'sqrt';
is warned({ sin($s) }), number('$s', 'Str'), 'sin';
is warned({ sign($s) }), number('$s', 'Str'), 'sign';
is warned({ floor($s) }), number('', 'Str'), 'floor takes the value';
is warned({ log($s) }), number('', 'Str'), 'so does log';
is warned({ abs($t) }), number('', 'Int'), 'a numeric type has no name';

# `.roots`
is 9.roots(2).^name, 'Seq', '.roots is a Seq';
is roots(9, 2).^name, 'Seq', 'roots() is a Seq';
is 5.roots("2").elems, 2, 'a numeric string counts';
throws-like { 5.roots("x") }, X::Str::Numeric, 'another string dies';
is 4.roots(0).raku, 'NaN', 'no roots';

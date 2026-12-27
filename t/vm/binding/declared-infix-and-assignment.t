use Test;

# An infix declared relative to `=` is at the level of an item assignment and,
# like `=`, takes a comma list on its right.
sub declaration(Str $trait) {
    "sub infix:<xy>(\$a, \$b) is $trait " ~ '{ "[$a $b]" }; '
}
sub gives(Str $trait, Str $code, $expected) {
    is EVAL("{declaration $trait}$code").gist, $expected, "is $trait: $code";
}

for 'looser(&infix:<=>)', 'equiv(&infix:<=>)' -> $trait {
    gives $trait, 'my $x; $x = 3 xy 4; $x', '3';
    gives $trait, 'my $x; ($x = 1 xy 2)', '[1 2]';
    gives $trait, 'my $x = 2; ($x += 1 xy 2)', '[3 2]';
    gives $trait, 'my $x = 2; $x += 1 xy 2; $x', '3';
    gives $trait, 'my $x; $x //= 1 xy 2; $x', '1';
    gives $trait, 'my $x; (5 xy $x = 2)', '[5 2]';
    gives $trait, 'my $x; 5 xy $x = 2; $x', '2';
    gives $trait, 'my %h; (%h<a> = 1 xy 2); %h', '{a => [1 2]}';
    gives $trait, 'my @x = 3 xy 4; @x', '[[3 4]]';
    gives $trait, 'my @x; @x = 3 xy 4, 5; @x', '[[3 4 5]]';
    gives $trait, 'my ($x, $y) = 1 xy 2, 3; $x', '[1 2 3]';
    gives $trait, '(1, 2 xy 3, 4)', '(1 [2 3 4])';
    gives $trait, '[1, 2 xy 3, 4]', '[1 [2 3 4]]';
    gives $trait, 'sub f(*@a) { @a.elems }; f 1, 2 xy 3, 4', '2';
    gives $trait, 'sub f(*@a) { @a.elems }; f(1, 2 xy 3)', '2';
    gives $trait, '1 xy 2 xy 3', '[1 [2 3]]';
    gives $trait, '1 xy 2 ?? 3 !! 4', '[1 3]';
    gives $trait, '1 ?? 2 !! 3 xy 4', '[2 4]';
    gives $trait, '1 xy 2 => 3', "[1 2\t3]";
    gives $trait, 'my $x; if $x = 1 xy 2 { $x }', '1';
}
# An initializer takes the infixes of the level of the `=`.
for 'looser(&infix:<=>)' => '1', 'equiv(&infix:<=>)' => '[1 2]' {
    gives .key, 'my $x = 1 xy 2; $x', .value;
    gives .key, 'my $x = 1 xy 2 if 1; $x', .value;
    gives .key, 'our $x = 1 xy 2; $x', .value;
    gives .key, 'state $x = 1 xy 2; $x', .value;
    gives .key, '(my $x = 1 xy 2)', '[1 2]';
    gives .key, 'my $x += 5 xy 6; $x', '5';
}
gives 'looser(&infix:<=>)', '(a => 1 xy 2)', "[a\t1 2]";
gives 'equiv(&infix:<=>)', '(a => 1 xy 2)', 'a => [1 2]';
gives 'looser(&infix:<=>)', 'my Int $x = 1 xy 2; $x', '1';
gives 'equiv(&infix:<=>)', 'class { has $.a = 1 xy 2 }.new.a', '[1 2]';
gives 'equiv(&infix:<=>) is assoc<right>', 'my $x; $x = 1 xy 2; $x', '[1 2]';
gives 'equiv(&infix:<=>) is assoc<right>', 'my $x = 1 xy 2; $x', '[1 2]';
gives 'tighter(&infix:<=>)', 'my $x = 1 xy 2; $x', '[1 2]';
gives 'tighter(&infix:<=>)', 'my $x; (5 xy $x = 2)', '[5 2]';
gives 'tighter(&infix:<,>)', 'my $x = 1 xy 2; $x', '1';
gives 'tighter(&infix:<,>)', 'my @a = 1 xy 2, 3; @a', '[[1 2] 3]';
gives 'looser(&infix:<,>)', 'my $x = 1 xy 2; $x', '1';

# `!` takes only an operator that answers a Bool.
sub refused(Str $code, $type, Str $message) {
    my $error;
    { EVAL $code; CATCH { default { $error = $_ } } }
    is $error.^name, $type.^name, $code;
    is $error.message, $message, 'its message';
}
for '' => 'default-infix', 'is equiv(&infix:<+>)' => 'additive',
    'is equiv(&infix:<~>)' => 'concatenation', 'is equiv(&infix:<..>)' => 'structural',
    'is equiv(&infix:<=>)' => 'list assignment' {
    refused "sub infix:<xy>(\$a, \$b) {.key} \{ True }; 1 !xy 2", X::Syntax::CannotMeta,
        "Cannot negate xy because {.value} operators are not iffy enough";
}
for 'is equiv(&infix:<==>)', 'is equiv(&infix:<%%>)', 'is tighter(&infix:<==>)' {
    is EVAL("sub infix:<xy>(\$a, \$b) $_ \{ True }; 1 !xy 2"), False, "$_ can be negated";
}
{
    sub infix:<≃>($a, $b) { $a eq $b }
    sub infix:<!≃>($a, $b) { "own" }
    is (1 !≃ 2), 'own', 'an operator that starts with a !';
}

# A word right before a parenthesis calls the routine, not the prefix.
refused 'sub prefix:<neg>($a) { "n$a" }; neg(1)', X::Undeclared::Symbols,
    "Undeclared routine:\n    neg used at line 1\n";
{
    sub neg($a) { "sub $a" }
    sub prefix:<neg>($a) { "prefix $a" }
    is neg(1), 'sub 1', 'the sub';
    is (neg 1), 'prefix 1', 'the prefix';
    is (neg (1)), 'prefix 1', 'the prefix before a space';
}
refused 'sub infix:<=~>($a, $b) { "m" }; 1 =~ 2', X::Obsolete,
    'Unsupported use of =~ to do pattern matching. In Raku please use: ~~.';

# The value of a pair. With a word as its key the pair is a term, whose value
# has the infixes of the level of the `=` and ends at a comma.
for 'equiv(&infix:<=>)', 'tighter(&infix:<=>)' -> $trait {
    gives $trait, '(a => 1 xy 2)', 'a => [1 2]';
    gives $trait, '(a => 1 xy 2 xy 3)', 'a => [1 [2 3]]';
    gives $trait, '(a => 1 xy 2, 3)', '(a => [1 2] 3)';
    gives $trait, 'my %h = a => 1 xy 2, b => 3; %h', '{a => [1 2], b => 3}';
    gives $trait, '{a => 1 xy 2, b => 3}', '{a => [1 2], b => 3}';
    gives $trait, 'sub f(*@a, *%h) { %h }; f 1, a => 1 xy 2', '{a => [1 2]}';
}
gives 'tighter(&infix:<=>)', '(1 => 1 xy 2)', '1 => [1 2]';
gives 'tighter(&infix:<=>)', 'my %h = "k" => 1 xy 2, 3; %h', '{k => [1 2 3]}';
gives 'equiv(&infix:<=>)', '(1 => 1 xy 2)', "[1\t1 2]";

done-testing;

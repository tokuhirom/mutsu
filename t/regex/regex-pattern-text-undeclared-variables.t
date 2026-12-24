use Test;
plan 14;

# The text `<$text>` compiles as a pattern may name only variables that exist.
for '@no', '%no', '$no', 'x @no y', '[ @no ]', 'a | %no' -> $text {
    throws-like { "a" ~~ /<$text>/ }, X::Undeclared, "undeclared: $text",
        message => / "is not declared" /;
}

# What looks like a variable but is none.
for '\$x' => 'a$x', q['$x'] => 'a$x', '<[$@x]>+' => '$x', 'a+ %b' => 'aba', 'a $' => 'a',
    '$<x>=a' => 'a' -> (:key($text), :value($string)) {
    ok $string ~~ /<$text>/, "no variable: $text";
}

sub inner($string) {
    my @words = <foo bar>;
    my $text = '@words';
    ~($string ~~ /<$text>/);
}
is inner('a bar'), 'bar', "an array of the routine";
{
    my @words = <foo bar>;
    my $text = '@words';
    is ("a foo" ~~ /<$text>/).Str, 'foo', 'an array of the block';
}

use v6;
use Test;

# Code of a regex that assigns a variable of the scope around it (#24508).

plan 21;

sub changed($text, &change) {
    $_ = $text;
    change($_);
    $_
}

{
    my &x;
    "ab" ~~ / a { &x = { 9 } } /;
    is x(), 9, 'a code variable';
    my &y = { 1 };
    "ab" ~~ / a <?{ &y = { 8 }; 1 }> /;
    is y(), 8, '... with a value, in an assertion';
    my &z;
    my regex r { a { &z = { 7 } } }
    "ab" ~~ / <r> /;
    is z(), 7, '... from a named regex';
}
{
    sub f { my &x; "ab" ~~ / a { &x = { 9 } } /; x() }
    is f(), 9, '... of a routine';
    is f(), 9, '... in each of its calls';
    sub g(&x is copy) { "ab" ~~ / a { &x = { 9 } } /; x() }
    is g({ 1 }), 9, 'a parameter `is copy`';
    sub h(&x) { "ab" ~~ / a { &x = { 9 } } /; x() }
    dies-ok { h({ 1 }) }, 'a read-only parameter is refused';
    sub routine { 1 }
    dies-ok { "ab" ~~ / a { &routine = { 9 } } / }, 'so is a routine';
}
{
    my $x = "o";
    is changed("ab", { s/ { $x = "z" } a /$x/ }), 'zb', 'the replacement sees what the pattern assigned';
    $x = "o";
    is changed("ab", { s:g/ . { $x = ~$/ } /[$x]/ }), '[b][b]', 's:g///: all matches come first';
    my $n = 0;
    is changed("ab", { s:g/ . { $n++ } /$n/ }), '22', '... with a counter';
    $n = 0;
    $_ = "ab";
    is S:g/ . { $n++ } /$n/, '22', 'S///';
    $n = 0;
    is changed("ab", { s:g[ . { $n++ } ] = $n }), '22', 'an assigned replacement';
    sub f($x is copy) { my $s = "ab"; $s ~~ s/ a { $x = "z" } /[$x]/; $s }
    is f(1), '[z]b', 'a parameter';
}
{
    $_ = "ab";
    s/ :my $x = "z"; a /{ $x ~= "q"; $x }/;
    is $_, 'zqb', 'the replacement assigns a variable of the pattern';
    is $x, 'zq', '... which keeps the value';
    s/ :my @l = 1, 2; z /{ @l.push(3) }/;
    is-deeply @l, [1, 2, 3], '... an array';
    s/ :my %h; q /{ %h<a> = 3 }/;
    is-deeply %h, { a => 3 }, '... a hash';
}
{
    $_ = "aab";
    s:g/ :my $x = 0; a /{ $x++ }{ $x }/;
    is $_, '0101b', 'each match has a variable of its own';
    is $x, 1, '... and the last one stays';
}
{
    sub f { my $s = "ab"; $s ~~ s/ :my $own = "z"; a /{ $own ~= "q"; $own }/; $own }
    is f(), 'zq', '... in a routine';
}

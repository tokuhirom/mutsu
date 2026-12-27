use v6;
use Test;

# `say`, `put`, `print` and `note` render one argument after another: what the
# rendering of one writes to a variable shows in the next.

plan 19;

sub printed(&code) {
    my $text = '';
    {
        my $*OUT = class { method print(*@a) { $text ~= @a.join; True }; method flush { } };
        my $*ERR = $*OUT;
        code();
    }
    $text.chomp
}

{
    my $n = 0;
    is printed({ say (1..3).map({ $n++; $_ }), $n }), '(1 2 3)3', 'say';
}
{
    my $n = 0;
    is printed({ print (1..3).map({ $n++; $_ }), $n }), '1 2 33', 'print';
}
{
    my $n = 0;
    is printed({ put (1..3).map({ $n++; $_ }), $n }), '1 2 33', 'put';
}
{
    my $n = 0;
    is printed({ note (1..3).map({ $n++; $_ }), $n }), '(1 2 3)3', 'note';
}
{
    my $n = 0;
    is printed({ say $n, (1..3).map({ $n++; $_ }), ' ', ($n) }), '0(1 2 3) 3',
        'a variable on both sides';
}
{
    my $n = 0;
    is printed({ say (1..3).map({ $n++; $_ }), "$n" }), '(1 2 3)0',
        'an interpolated string is read before';
}
{
    my $n = 0;
    is printed({ say (1..3).map({ $n++; $_ }), $n + 0 }), '(1 2 3)0', 'and so is a sum';
}
{
    my $n = 0;
    my $s = gather { $n++; take 1; $n++ };
    is printed({ say $s, $n }), '(1)2', 'a gather in a variable';
}
{
    my $n = 0;
    my class Loud { method gist { $n++; 'L' }; method Str { $n += 10; 'S' } }
    is printed({ say Loud.new, $n, Loud.new, $n }), 'L1L2', 'a user gist';
    $n = 0;
    is printed({ print Loud.new, $n, Loud.new, $n }), 'S10S20', 'a user Str';
}
{
    my $n = 0;
    sub counted() { say (1..2).map({ $n++; $_ }), $n }
    is printed(&counted), '(1 2)2', 'the variable of an enclosing scope';
    is $n, 2, 'which keeps its value';
}
{
    my $n = 0;
    sub parameter($p is copy) { say (1..2).map({ $p++; $_ }), $p }
    is printed({ parameter(5) }), '(1 2)7', 'a parameter';
}
{
    my Int $n = 0;
    is printed({ say (1..2).map({ $n++; $_ }), $n }), '(1 2)2', 'a typed variable';
    my int $i = 0;
    is printed({ say (1..2).map({ $i++; $_ }), $i }), '(1 2)2', 'a native variable';
}
{
    my $x = 1;
    my $y := $x;
    is printed({ say (1..2).map({ $x++; $_ }), $y }), '(1 2)3', 'a bound variable';
    my %h;
    my $e := %h<a>;
    is printed({ say $x, $e }), '3(Any)', 'a variable bound to a missing element';
    nok %h<a>:exists, 'which stays missing';
}
{
    my $slip = slip(1, 2);
    is printed({ say 'a'.uc, $slip }), 'A(1 2)', 'a Slip in a variable is one argument';
}

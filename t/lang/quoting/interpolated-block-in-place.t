use Test;

# A block in a string whose body is one plain expression is evaluated in
# place, without a scope of its own (#22733). Expected values are rakudo's.

plan 41;

my $x = 5;
my @a = 1, 2, 3;
my %h = a => 1;
sub f($n) { $n * 2 }
sub none() { Empty }
sub lst() { 1, 2 }
sub who() { callframe(1).code.^name }
class P {
    has $.v = 1; has $!w = 2;
    method w() { $!w }
    method set($n) { $!w = $n }
    method both() { "{self.w} {$!w} {$.v}" }
    method Str() { "<$!v>" }
}
my $p = P.new;

is "a{$x}b", 'a5b', 'a variable';
is "a{$x + 1}b", 'a6b', 'an operator';
is "a{-$x}b", 'a-5b', 'a prefix operator';
is "a{$x > 3 ?? 'y' !! 'n'}b", 'ayb', 'a ternary';
is "a{f($x)}b", 'a10b', 'a call';
is "a{f 1}b", 'a2b', 'a listop call';
is "a{$p.v}b", 'a1b', 'a method call';
is "a{$p.w + f($p.v)}b", 'a4b', 'nested calls';
is $p.both, '2 2 1', 'reads of an object in its method';
is "a{$p}b", 'a<1>b', 'an object is stringified by its method';
is "a{@a}b", 'a1 2 3b', 'an array';
is "a{%h}b", "a{%h.Str}b", 'a hash';
is "a{@a[1]}b", 'a2b', 'an element';
is "a{%h<a>}b", 'a1b', 'a hash element';
is "a{@a.map(* + 1)}b", 'a2 3 4b', 'a Seq';
is "a{@a.join('-')}b", 'a1-2-3b', 'an array method';
is "a{none()}b", 'ab', 'an empty Slip';
is "a{lst()}b", 'a1 2b', 'a list';
is "a{@a.elems}b{@a.elems}c", 'a3b3c', 'two blocks';
is "a{$x // 3}b", 'a5b', 'defined-or';
is "a{"b{$x}c"}d", 'ab5cd', 'a block in the string of a block';

is "a{
    $x + 1
}b", 'a6b', 'a block over several lines';

is "a{who()}b", 'aBlockb', 'the caller of a routine called in it is a block';
{
    my $y = 1;
    sub bump() { $y++; $y }
    is "{$y} {bump()} {$y}", '1 2 2', 'each block is a string before the next one runs';
}
{
    my @seen;
    for 1..3 { @seen.push: "{$_}" }
    is @seen.join(','), '1,2,3', 'the topic';
    is (1..3).map({ "<{$_ * 2}>" }).join, '<2><4><6>', 'the topic of a mapped block';
}
{
    my $u;
    my $w = '';
    { my $s = "a{$u}b"; CONTROL { when CX::Warn { $w = .message.lines[0]; .resume } } }
    like $w, /'$u'/, 'the warning about an undefined variable names it';
}

# These need the scope.
{
    my $s = "a{my $z = 3; $z + 1}b";
    is $s, 'a4b', 'a declaration';
    my $z = 7;
    is "a{my $z = 3; $z}b$z", 'a3b7', 'which hides an outer variable only inside';
    is "a{$x = 6; $x}b$x", 'a6b6', 'an assignment';
    $x = 5;
    is "a{do { 4 }}b", 'a4b', 'a nested do';
    is "a{if $x { 'yes' }}b", 'ayesb', 'a statement';
    is "a{}b", 'ab', 'an empty block';
    is "a{'xyz' ~~ /y/}b", 'ayb', 'a match';
}
is "a{$p.set(9); $p.w}b", 'a9b', 'two statements';
is "a{@a.grep({ $_ > 1 })}b", 'a2 3b', 'a closure as an argument';
{
    my $r = "abc" ~~ /b/;
    is "{$/}", 'b', 'the match variable';
    is "{$/.from}", '1', 'and its methods';
}
{
    my $line = 0;
    sub here() { $line = callframe(1).line; '' }
    my $s = "{here()}"; my $l = $?LINE;
    is $line, $l, 'the line of a call in a block';
}
throws-like { my $s = "a{die 'x'}b" }, X::AdHoc, message => 'x', 'an exception';
{
    sub g() { my $s = "a{return 5}b"; 6 }
    is g(), 5, 'a return';
}

use Test;

# A `for` over a `.map` pulls one element per iteration. After the first one
# the block is called without the loops' setup, so each test looks at a later
# element.

plan 36;

my @a = 1 .. 6;
my $k = 10;

{
    my @got;
    for @a.map({ $_ + $k }) { @got.push($_) }
    is @got, (11 .. 16), 'a block that reads an outer variable';
}
{
    my @log;
    for @a.map({ @log.push("m$_"); $_ + $k }) { @log.push("b$_"); last if $_ == 13 }
    is @log.join(' '), 'm1 b11 m2 b12 m3 b13', 'the block runs just before its iteration';
}
{
    my @got;
    my $f = 1;
    for @a.map({ $_ * $f }) { @got.push($_); $f = 100 if $_ == 2 }
    is @got.join(' '), '1 2 300 400 500 600', 'the loop body changes the outer variable';
}
{
    my @b = 1, 2, 3, 4;
    my @got;
    for @b.map({ $_ + $k }) { @got.push($_); @b[3] = 40 if $_ == 12 }
    is @got.join(' '), '11 12 13 50', 'a store to an element not yet read';
}
{
    my @b = 1, 2, 3;
    my @got;
    for @b.map({ $_ + $k }) { @got.push($_); @b.push(9) if $_ == 13 }
    is @got.join(' '), '11 12 13 19', 'a push while the last element is handled';
}
{
    my @b = 1, 2, 3, 4;
    my @got;
    for @b.map({ $_ + $k }) { @got.push($_); @b = 7, 8, 9, 10 if $_ == 12 }
    is @got.join(' '), '11 12 13 14', 'the body assigns the array: the old elements go on';
}
{
    my @b = 1, 2, 3, 4;
    my @got;
    for @b.map({ @b = 7, 8, 9, 10 if $_ == 2; $_ + $k }) { @got.push($_) }
    is @got.join(' '), '11 12 13 14', 'the block assigns the array: the old elements go on';
}
{
    my @got;
    for @a.map({ next if $_ %% 2; $_ + $k }) { @got.push($_) }
    is @got.join(' '), '11 13 15', 'next in the block';
}
{
    my @got;
    my $after = 0;
    for @a.map({ last if $_ == 4; $_ + $k }) { @got.push($_); $after++ }
    is @got.join(' '), '11 12 13', 'last in the block';
    is $after, 3, 'and the loop ends with it';
}
{
    my @got;
    for ^3 -> $o {
        for @a.map({ last if $_ == 3; $_ + $o }) { @got.push($_) }
        @got.push('|');
    }
    is @got.join(' '), '1 2 | 2 3 | 3 4 |', 'last of the block leaves the loop around it alone';
}
{
    my @got;
    for @a.map({ $_ %% 2 ?? Empty !! $_ + $k }) { @got.push($_) }
    is @got.join(' '), '11 13 15', 'a block that answers Empty';
}
{
    my @got;
    for @a.map({ slip $_, $_ + $k }) { @got.push($_); last if @got == 5 }
    is @got.join(' '), '1 11 2 12 3', 'a block that slips two';
}
{
    my @got;
    for @a.head(3).map({ ($_ + $k ... *).Slip }) { @got.push($_); last if @got == 4 }
    is @got.join(' '), '11 12 13 14', 'a block that slips an endless list';
}
{
    my $calls = 0;
    my @got;
    try { for @a.map({ $calls++; die "at $_" if $_ == 3; $_ + $k }) { @got.push($_) }; 1 }
    is @got.join(' '), '11 12', 'a block that dies at a later element';
    is $!.message, 'at 3', 'with its message';
    is $calls, 3, 'no element is mapped after it';
}
{
    my $it = @a.map({ die "at $_" if $_ == 3; $_ + $k }).iterator;
    my @got;
    for ^6 { my $v = try $it.pull-one; @got.push($v // 'died') }
    is @got.join(' '), '11 12 died 14 15 16', 'an iterator goes on after the element that died';
}
{
    my @b = 1, 'x', 2.5, Nil, Int, (1, 2), 4;
    my @got;
    for @b.map({ .defined ?? .Str !! 'undef' }) { @got.push($_) }
    is @got.join(','), '1,x,2.5,undef,undef,1 2,4', 'elements of several kinds';
}
{
    my @b = (1, 2), (3, 4), (5, 6);
    my @got;
    for @b.map({ .[1] }) { @got.push($_) }
    is @got.join(' '), '2 4 6', 'a subscript of the topic';
}
{
    my @b = 1, 2, 3, 4;
    for @b.map({ $_++ }) { }
    is @b.join(' '), '2 3 4 5', 'a block that writes its topic';
}
{
    my @b = 1, 2, 3, 4;
    my @got;
    for @b.map(-> $x is rw { $x += $k; $x }) { @got.push($_) }
    is @b.join(' '), '11 12 13 14', 'an is rw parameter';
}
{
    my @got;
    for @a.map(-> $x { $x + $k }) { @got.push($_) }
    is @got, (11 .. 16), 'a pointy block';
}
{
    my @got;
    for @a.map(-> Int $x { $x + $k }) { @got.push($_) }
    is @got, (11 .. 16), 'a typed parameter';
}
{
    my @b = 1, 2, 'x', 4;
    my @got;
    try { for @b.map(-> Int $x { $x + $k }) { @got.push($_) }; 1 }
    is @got.join(' '), '11 12', 'a typed parameter refuses a later element';
    ok $!.defined, 'with an exception';
}
{
    my @got;
    for @a.map(-> $x, $y { $x * $y + $k }) { @got.push($_) }
    is @got.join(' '), '12 22 40', 'two elements a call';
}
{
    my @got;
    for @a.map({ $_ + $k }) -> $x, $y { @got.push("$x-$y") }
    is @got.join(' '), '11-12 13-14 15-16', 'two results an iteration';
}
{
    my @got;
    for @a.map({ $_ + $k }).map({ $_ * 2 + $k }) { @got.push($_); last if @got == 3 }
    is @got.join(' '), '32 34 36', 'a map of a map';
}
{
    my @got;
    for (1 .. 5).map({ $_ + $k }) { @got.push($_) }
    is @got, (11 .. 15), 'a range';
}
{
    my sub r($x) { $x + $k }
    my @got;
    for @a.map(&r) { @got.push($_) }
    is @got, (11 .. 16), 'a sub';
}
{
    my @got;
    my @seen;
    $_ = 'outer';
    for @a.head(3).map({ @seen.push($_); $_ + $k }) { @got.push($_) }
    is $_, 'outer', 'the topic outside is left alone';
    is @seen.join(' '), '1 2 3', 'and the block had its own';
}
{
    package P { our $n = 5; our sub seq(@l) { @l.map({ $n + $_ }) } }
    my @got;
    for P::seq(@a) { @got.push($_) }
    is @got.join(' '), '6 7 8 9 10 11', 'a block of another package';
}
{
    sub f(@l) { for @l.map({ return "r$_" if $_ == 3; $_ }) { } ; 'end' }
    is f(@a), 'r3', 'return in the block leaves the routine around it';
}
{
    my $s = 0;
    for @a.map({ $s += $_; $s }) { $s += 100 if $_ == 3 }
    is $s, 121, 'the block writes an outer variable the body writes too';
}

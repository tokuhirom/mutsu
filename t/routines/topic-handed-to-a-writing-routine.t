use Test;

# A block whose topic is an element hands the element's container to a routine
# that writes into its argument (#26005), and after `$_ := $x` the container
# of $x.

plan 122;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.grep({ st($_); True }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.grep({ st($_); True }); say @r; say @';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.grep({ al($_); True }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.grep({ al($_); True ';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.grep({ rw($_); True }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.grep({ rw($_); True }); say @';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my $r = @a.first({ st($_); $_ > 11 }); out $r; out @a;
    is @out.join('~'), '12~[11 12]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my $r = @a.first({ st($_); $_ > 11 }); say $r; s';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my $r = @a.first({ al($_); $_ > 11 }); out $r; out @a;
    is @out.join('~'), '12~[11 12]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my $r = @a.first({ al($_); $_ >';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my $r = @a.first({ rw($_); $_ > 11 }); out $r; out @a;
    is @out.join('~'), '12~[11 12]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my $r = @a.first({ rw($_); $_ > 11 }); s';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = grep { st($_); True }, @a; out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = grep { st($_); True }, @a; say @r; say @';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = grep { al($_); True }, @a; out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = grep { al($_); True }, ';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = grep { rw($_); True }, @a; out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = grep { rw($_); True }, @a; say @';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ given $_ { st($_) }; $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ given $_ { st($_) }; $_ }); say';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.map({ given $_ { al($_) }; $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.map({ given $_ { al(';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ given $_ { rw($_) }; $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ given $_ { rw($_) }; $_';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ given $_ { st($_) }; st($_); $_ }); out @r; out @a;
    is @out.join('~'), '[21 22]~[21 22]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ given $_ { st($_) }; st($_); $_';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.map({ given $_ { al($_) }; al($_); $_ }); out @r; out @a;
    is @out.join('~'), '[21 22]~[21 22]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.map({ given $_ { al(';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ given $_ { rw($_) }; rw($_); $_ }); out @r; out @a;
    is @out.join('~'), '[21 22]~[21 22]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ given $_ { rw($_) }; rw';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ with $_ { st($_) }; $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ with $_ { st($_) }; $_ }); say ';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.map({ with $_ { al($_) }; $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.map({ with $_ { al($';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ with $_ { rw($_) }; $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ with $_ { rw($_) }; $_ ';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ for $_ { st($_) }; $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ for $_ { st($_) }; $_ }); say @';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.map({ for $_ { al($_) }; $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.map({ for $_ { al($_';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ for $_ { rw($_) }; $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ for $_ { rw($_) }; $_ }';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ do { st($_) }; $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ do { st($_) }; $_ }); say @r; s';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.map({ do { al($_) }; $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.map({ do { al($_) };';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ do { rw($_) }; $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ do { rw($_) }; $_ }); s';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; for @a { for @a { st($_) }; st($_) }; out "-"; out @a;
    is @out.join('~'), '-~[31 32]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; for @a { for @a { st($_) }; st($_) }; say "-"; s';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; for @a { for @a { al($_) }; al($_) }; out "-"; out @a;
    is @out.join('~'), '-~[31 32]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; for @a { for @a { al($_) }; al(';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; for @a { for @a { rw($_) }; rw($_) }; out "-"; out @a;
    is @out.join('~'), '-~[31 32]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; for @a { for @a { rw($_) }; rw($_) }; sa';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ $_ := $g; st($_) }); out @r, $g; out @a;
    is @out.join('~'), '[17 27]27~[1 2]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ $_ := $g; st($_) }); say @r, $g';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.map({ $_ := $g; al($_) }); out @r, $g; out @a;
    is @out.join('~'), '[17 27]27~[1 2]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.map({ $_ := $g; al($';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ $_ := $g; rw($_) }); out @r, $g; out @a;
    is @out.join('~'), '[17 27]27~[1 2]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ $_ := $g; rw($_) }); sa';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; for @a { $_ := $g; st($_) }; out $g; out @a;
    is @out.join('~'), '27~[1 2]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; for @a { $_ := $g; st($_) }; say $g; say @a';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; for @a { $_ := $g; al($_) }; out $g; out @a;
    is @out.join('~'), '27~[1 2]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; for @a { $_ := $g; al($_) }; sa';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; for @a { $_ := $g; rw($_) }; out $g; out @a;
    is @out.join('~'), '27~[1 2]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; for @a { $_ := $g; rw($_) }; say $g; say';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.grep({ $_ := $g; st($_); True }); out @r, $g; out @a;
    is @out.join('~'), '[1 2]27~[1 2]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.grep({ $_ := $g; st($_); True }); say';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.grep({ $_ := $g; al($_); True }); out @r, $g; out @a;
    is @out.join('~'), '[1 2]27~[1 2]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.grep({ $_ := $g; al(';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.grep({ $_ := $g; rw($_); True }); out @r, $g; out @a;
    is @out.join('~'), '[1 2]27~[1 2]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.grep({ $_ := $g; rw($_); True';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; try { for @a.kv { st($_) } }; out $!.defined; out @a;
    is @out.join('~'), 'True~[1 2]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; try { for @a.kv { st($_) } }; say $!.defined; sa';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; try { for @a.kv { al($_) } }; out $!.defined; out @a;
    is @out.join('~'), 'True~[1 2]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; try { for @a.kv { al($_) } }; s';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; try { for @a.kv { rw($_) } }; out $!.defined; out @a;
    is @out.join('~'), 'True~[1 2]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; try { for @a.kv { rw($_) } }; say $!.def';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.deepmap({ st($_); $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.deepmap({ st($_); $_ }); say @r; say ';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.deepmap({ al($_); $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.deepmap({ al($_); $_';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.deepmap({ rw($_); $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.deepmap({ rw($_); $_ }); say ';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.nodemap({ st($_); $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.nodemap({ st($_); $_ }); say @r; say ';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.nodemap({ al($_); $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.nodemap({ al($_); $_';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.nodemap({ rw($_); $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.nodemap({ rw($_); $_ }); say ';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.flatmap({ st($_); $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.flatmap({ st($_); $_ }); say @r; say ';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.flatmap({ al($_); $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.flatmap({ al($_); $_';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.flatmap({ rw($_); $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.flatmap({ rw($_); $_ }); say ';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.duckmap({ st($_); $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.duckmap({ st($_); $_ }); say @r; say ';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.duckmap({ al($_); $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.duckmap({ al($_); $_';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.duckmap({ rw($_); $_ }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.duckmap({ rw($_); $_ }); say ';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ |(st($_), 5) }); out @r; out @a;
    is @out.join('~'), '[11 5 12 5]~[11 12]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ |(st($_), 5) }); say @r; say @a';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.map({ |(al($_), 5) }); out @r; out @a;
    is @out.join('~'), '[11 5 12 5]~[11 12]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a.map({ |(al($_), 5) }';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ |(rw($_), 5) }); out @r; out @a;
    is @out.join('~'), '[11 5 12 5]~[11 12]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a.map({ |(rw($_), 5) }); say @r';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my %h = a=>1; my @r = %h.values.map({ st($_); $_ }); out @r, %h; out @a;
    is @out.join('~'), '[11]{a => 11}~[1 2]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my %h = a=>1; my @r = %h.values.map({ st($_); $_';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my %h = a=>1; my @r = %h.values.map({ al($_); $_ }); out @r, %h; out @a;
    is @out.join('~'), '[11]{a => 11}~[1 2]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my %h = a=>1; my @r = %h.values';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my %h = a=>1; my @r = %h.values.map({ rw($_); $_ }); out @r, %h; out @a;
    is @out.join('~'), '[11]{a => 11}~[1 2]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my %h = a=>1; my @r = %h.values.map({ rw';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my %h = a=>1; my @r = %h.values.grep({ st($_); True }); out @r, %h; out @a;
    is @out.join('~'), '[11]{a => 11}~[1 2]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my %h = a=>1; my @r = %h.values.grep({ st($_); T';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my %h = a=>1; my @r = %h.values.grep({ al($_); True }); out @r, %h; out @a;
    is @out.join('~'), '[11]{a => 11}~[1 2]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my %h = a=>1; my @r = %h.values';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my %h = a=>1; my @r = %h.values.grep({ rw($_); True }); out @r, %h; out @a;
    is @out.join('~'), '[11]{a => 11}~[1 2]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my %h = a=>1; my @r = %h.values.grep({ r';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a[0,1].grep({ st($_); True }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a[0,1].grep({ st($_); True }); say @r; ';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a[0,1].grep({ al($_); True }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my @r = @a[0,1].grep({ al($_); ';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a[0,1].grep({ rw($_); True }); out @r; out @a;
    is @out.join('~'), '[11 12]~[11 12]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my @r = @a[0,1].grep({ rw($_); True }); ';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my int @n = 1,2; my @r = @n.map({ st($_); $_ }); out @r, @n; out @a;
    is @out.join('~'), '[11 12][11 12]~[1 2]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my int @n = 1,2; my @r = @n.map({ st($_); $_ });';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my int @n = 1,2; my @r = @n.map({ al($_); $_ }); out @r, @n; out @a;
    is @out.join('~'), '[11 12][11 12]~[1 2]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my int @n = 1,2; my @r = @n.map';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my int @n = 1,2; my @r = @n.map({ rw($_); $_ }); out @r, @n; out @a;
    is @out.join('~'), '[11 12][11 12]~[1 2]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my int @n = 1,2; my @r = @n.map({ rw($_)';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my int @n = 1,2; my @r = @n.grep({ st($_); True }); out @r, @n; out @a;
    is @out.join('~'), '[11 12][11 12]~[1 2]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my int @n = 1,2; my @r = @n.grep({ st($_); True ';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my int @n = 1,2; my @r = @n.grep({ al($_); True }); out @r, @n; out @a;
    is @out.join('~'), '[11 12][11 12]~[1 2]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my int @n = 1,2; my @r = @n.gre';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my int @n = 1,2; my @r = @n.grep({ rw($_); True }); out @r, @n; out @a;
    is @out.join('~'), '[11 12][11 12]~[1 2]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my int @n = 1,2; my @r = @n.grep({ rw($_';
}

{
    @out = ();
    sub st(\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my ($p,$q)=1,2; my @r = ($p,$q).grep({ st($_); True }); out @r, $p, $q; out @a;
    is @out.join('~'), '[11 12]1112~[1 2]', 'sub st(\\x) { x = x + 10 }; my @a = 1, 2; my $g = 7; my ($p,$q)=1,2; my @r = ($p,$q).grep({ st($_); T';
}

{
    @out = ();
    sub al(\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my ($p,$q)=1,2; my @r = ($p,$q).grep({ al($_); True }); out @r, $p, $q; out @a;
    is @out.join('~'), '[11 12]1112~[1 2]', 'sub al(\\x) { my $y := x; $y = $y + 10; x }; my @a = 1, 2; my $g = 7; my ($p,$q)=1,2; my @r = ($p,$q)';
}

{
    @out = ();
    sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my ($p,$q)=1,2; my @r = ($p,$q).grep({ rw($_); True }); out @r, $p, $q; out @a;
    is @out.join('~'), '[11 12]1112~[1 2]', 'sub rw($x is rw) { $x = $x + 10 }; my @a = 1, 2; my $g = 7; my ($p,$q)=1,2; my @r = ($p,$q).grep({ r';
}

{
    @out = ();
    my @a = 1, 2; my $g = 7; sub st(\x) { x = x + 10 }; sub al(\x) { my $y := x; $y = $y + 10; x }; sub rw($x is rw) { $x = $x + 10 }; my @r = @a.map({ $_ := $g; st($_) }); out @r, $g; out @a;
    is @out.join('~'), '[17 27]27~[1 2]', 'my @a = 1, 2; my $g = 7; sub st(\\x) { x = x + 10 }; sub al(\\x) { my $y := x; $y = $y + 10; x }; sub ';
}

{
    @out = ();
    my @a = 1, 2; my $g = 7; sub st(\x) { x = x + 10 }; sub al(\x) { my $y := x; $y = $y + 10; x }; sub rw($x is rw) { $x = $x + 10 }; for @a { $_ := $g; st($_) }; out $g; out @a;
    is @out.join('~'), '27~[1 2]', 'my @a = 1, 2; my $g = 7; sub st(\\x) { x = x + 10 }; sub al(\\x) { my $y := x; $y = $y + 10; x }; sub ';
}

{
    @out = ();
    my @a = 1, 2; my $g = 7; sub st(\x) { x = x + 10 }; sub al(\x) { my $y := x; $y = $y + 10; x }; sub rw($x is rw) { $x = $x + 10 }; my @r = @a.grep({ $_ := $g; st($_); True }); out @r, $g; out @a;
    is @out.join('~'), '[1 2]27~[1 2]', 'my @a = 1, 2; my $g = 7; sub st(\\x) { x = x + 10 }; sub al(\\x) { my $y := x; $y = $y + 10; x }; sub ';
}

{
    @out = ();
    my @a=1,2,3; sub st(\x) { x = x + 10 }; my @r = @a.map({ given $_ { st($_) }; $_ }); out @r; out @a;
    is @out.join('~'), '[11 12 13]~[11 12 13]', 'my @a=1,2,3; sub st(\\x) { x = x + 10 }; my @r = @a.map({ given $_ { st($_) }; $_ }); say @r; say @a';
}

{
    @out = ();
    my @a=1,2,3; sub al(\x) { my $y := x; $y = $y + 10; x }; my @r = @a.map({ given $_ { al($_) }; $_ }); out @r; out @a;
    is @out.join('~'), '[11 12 13]~[11 12 13]', 'my @a=1,2,3; sub al(\\x) { my $y := x; $y = $y + 10; x }; my @r = @a.map({ given $_ { al($_) }; $_ })';
}

{
    @out = ();
    my @a=1,2,3; my @r = @a.map({ given $_ { $_++ }; $_ }); out @r; out @a;
    is @out.join('~'), '[2 3 4]~[2 3 4]', 'my @a=1,2,3; my @r = @a.map({ given $_ { $_++ }; $_ }); say @r; say @a';
}

{
    @out = ();
    my @a=1,2,3; my @r = @a.map({ given $_ { my $y := $_; $y++ }; $_ }); out @r; out @a;
    is @out.join('~'), '[2 3 4]~[2 3 4]', 'my @a=1,2,3; my @r = @a.map({ given $_ { my $y := $_; $y++ }; $_ }); say @r; say @a';
}

{
    @out = ();
    my @a=1,2,3; my @r = @a.map({ with $_ { my $y := $_; $y++ }; $_ }); out @r; out @a;
    is @out.join('~'), '[2 3 4]~[2 3 4]', 'my @a=1,2,3; my @r = @a.map({ with $_ { my $y := $_; $y++ }; $_ }); say @r; say @a';
}

{
    @out = ();
    my @a=1,2,3; my @r = @a.map({ given $_ { given $_ { my $y := $_; $y++ } }; $_ }); out @r; out @a;
    is @out.join('~'), '[2 3 4]~[2 3 4]', 'my @a=1,2,3; my @r = @a.map({ given $_ { given $_ { my $y := $_; $y++ } }; $_ }); say @r; say @a';
}

{
    @out = ();
    my @a=1,2,3; my @p = @a.map({ given $_ { \($_) } }); out @a;
    is @out.join('~'), '[1 2 3]', 'my @a=1,2,3; my @p = @a.map({ given $_ { \\($_) } }); say @a';
}

{
    @out = ();
    my @a=1,2,3; my @p = @a.map({ given $_ { -> { $_++ } } }); $_() for @p; out @a;
    is @out.join('~'), '[2 3 4]', 'my @a=1,2,3; my @p = @a.map({ given $_ { -> { $_++ } } }); $_() for @p; say @a';
}

{
    @out = ();
    my @a=1,2,3; my @p = @a.map({ .&{ $_++ } }); out @a;
    is @out.join('~'), '[2 3 4]', 'my @a=1,2,3; my @p = @a.map({ .&{ $_++ } }); say @a';
}

{
    @out = ();
    my @a=1,2,3; my @p = @a.map({ for $_ { my $y := $_; $y++ }; $_ }); out @a, @p;
    is @out.join('~'), '[2 3 4][2 3 4]', 'my @a=1,2,3; my @p = @a.map({ for $_ { my $y := $_; $y++ }; $_ }); say @a, @p';
}

{
    @out = ();
    my @a=1,2,3; my @p = @a.map({ if $_ { my $y := $_; $y++ }; $_ }); out @a, @p;
    is @out.join('~'), '[2 3 4][2 3 4]', 'my @a=1,2,3; my @p = @a.map({ if $_ { my $y := $_; $y++ }; $_ }); say @a, @p';
}

{
    @out = ();
    my @a=1,2,3; my @p = @a.map({ given $_ { when 2 { my $y := $_; $y++ }; default { $_ = 9 } }; $_ }); out @a, @p;
    is @out.join('~'), '[9 3 9][9 3 9]', 'my @a=1,2,3; my @p = @a.map({ given $_ { when 2 { my $y := $_; $y++ }; default { $_ = 9 } }; $_ }); ';
}

{
    @out = ();
    my @a=1,2,3; my @p = @a.map({ given $_ { when 2 { st($_) }; default { st($_) } }; $_ }); sub st(\x) { x = x + 10 }; out @a, @p;
    is @out.join('~'), '[11 12 13][11 12 13]', 'my @a=1,2,3; my @p = @a.map({ given $_ { when 2 { st($_) }; default { st($_) } }; $_ }); sub st(\\x) ';
}

{
    @out = ();
    my @a=1,2,3; for @a { given $_ { my $y := $_; $y++ } }; out @a;
    is @out.join('~'), '[2 3 4]', 'my @a=1,2,3; for @a { given $_ { my $y := $_; $y++ } }; say @a';
}

{
    @out = ();
    my @a=1,2,3; for @a { given $_ { st($_) } }; sub st(\x) { x = x + 10 }; out @a;
    is @out.join('~'), '[11 12 13]', 'my @a=1,2,3; for @a { given $_ { st($_) } }; sub st(\\x) { x = x + 10 }; say @a';
}

{
    @out = ();
    my int @a=1,2,3; my @p = @a.map({ given $_ { st($_) }; $_ }); sub st(\x) { x = x + 10 }; out @a, @p;
    is @out.join('~'), '[11 12 13][11 12 13]', 'my int @a=1,2,3; my @p = @a.map({ given $_ { st($_) }; $_ }); sub st(\\x) { x = x + 10 }; say @a, @p';
}

{
    @out = ();
    my @a=1,2,3; my @p = @a.map({ st($_) given $_; $_ }); sub st(\x) { x = x + 10 }; out @a, @p;
    is @out.join('~'), '[11 12 13][11 12 13]', 'my @a=1,2,3; my @p = @a.map({ st($_) given $_; $_ }); sub st(\\x) { x = x + 10 }; say @a, @p';
}

{
    @out = ();
    my @a=1,2,3; my $g=7; my @p = @a.map({ given $_ { $_ := $g; $_++ }; $_ }); out @a, @p, $g;
    is @out.join('~'), '[1 2 3][1 2 3]10', 'my @a=1,2,3; my $g=7; my @p = @a.map({ given $_ { $_ := $g; $_++ }; $_ }); say @a, @p, $g';
}

{
    @out = ();
    my $g=7; sub al(\x) { my $y := x; $y = $y + 10; x }; for 1,2 { $_ := $g; al($_) }; out $g;
    is @out.join('~'), '27', 'my $g=7; sub al(\\x) { my $y := x; $y = $y + 10; x }; for 1,2 { $_ := $g; al($_) }; say $g';
}

{
    @out = ();
    my $g=7; sub al(\x) { my $y := x; $y = $y + 10; x }; for 1,2 { $_ := $g; my $z := $_; $z++ }; out $g;
    is @out.join('~'), '9', 'my $g=7; sub al(\\x) { my $y := x; $y = $y + 10; x }; for 1,2 { $_ := $g; my $z := $_; $z++ }; say $g';
}

{
    @out = ();
    my $g=7; sub al(\x) { my $y := x; $y = $y + 10; x }; for 1,2 { my $h := $g; al($h) }; out $g;
    is @out.join('~'), '27', 'my $g=7; sub al(\\x) { my $y := x; $y = $y + 10; x }; for 1,2 { my $h := $g; al($h) }; say $g';
}

{
    @out = ();
    my $g=7; sub al(\x) { my $y := x; $y = $y + 10; x }; given 1 { $_ := $g; al($_) }; out $g;
    is @out.join('~'), '17', 'my $g=7; sub al(\\x) { my $y := x; $y = $y + 10; x }; given 1 { $_ := $g; al($_) }; say $g';
}

{
    @out = ();
    my $g=7; sub st(\x) { x = x + 10; x }; given 1 { $_ := $g; st($_) }; out $g;
    is @out.join('~'), '17', 'my $g=7; sub st(\\x) { x = x + 10; x }; given 1 { $_ := $g; st($_) }; say $g';
}

{
    @out = ();
    my $g=7; sub al(\x) { my $y := x; $y = $y + 10; x }; { $_ := $g; al($_) }; out $g;
    is @out.join('~'), '17', 'my $g=7; sub al(\\x) { my $y := x; $y = $y + 10; x }; { $_ := $g; al($_) }; say $g';
}

{
    @out = ();
    my $g=7; sub al(\x) { my $y := x; $y = $y + 10; x }; $_ := $g; al($_); out $g, $_;
    is @out.join('~'), '1717', 'my $g=7; sub al(\\x) { my $y := x; $y = $y + 10; x }; $_ := $g; al($_); say $g, $_';
}

{
    @out = ();
    my $g=7; sub al(\x) { my $y := x; $y = $y + 10; x }; $_ := $g; al($_); al($_); $_++; out $g, $_;
    is @out.join('~'), '2828', 'my $g=7; sub al(\\x) { my $y := x; $y = $y + 10; x }; $_ := $g; al($_); al($_); $_++; say $g, $_';
}

{
    @out = ();
    my $g=7; sub al(\x) { my $y := x; $y = $y + 10; x }; my &b = { $_ := $g; al($_) }; b(1); b(2); out $g;
    is @out.join('~'), '27', 'my $g=7; sub al(\\x) { my $y := x; $y = $y + 10; x }; my &b = { $_ := $g; al($_) }; b(1); b(2); say $';
}

{
    @out = ();
    my $g=7; sub al($x is rw) { $x++ }; for 1,2 { $_ := $g; al($_) }; out $g;
    is @out.join('~'), '9', 'my $g=7; sub al($x is rw) { $x++ }; for 1,2 { $_ := $g; al($_) }; say $g';
}

{
    @out = ();
    my $g=7; sub al($x is raw) { my $y := $x; $y++ }; for 1,2 { $_ := $g; al($_) }; out $g;
    is @out.join('~'), '9', 'my $g=7; sub al($x is raw) { my $y := $x; $y++ }; for 1,2 { $_ := $g; al($_) }; say $g';
}

{
    @out = ();
    my @a=1,2; my @r = @a.map({ $_ := 5; $_ }); out @a, @r;
    is @out.join('~'), '[1 2][5 5]', 'my @a=1,2; my @r = @a.map({ $_ := 5; $_ }); say @a, @r';
}

{
    @out = ();
    my @a=1,2; my $g=7; my @r = @a.map({ my $z := $_; $z++; $_ := $g; $_++; $_ }); out @a, @r, $g;
    is @out.join('~'), '[2 3][8 9]9', 'my @a=1,2; my $g=7; my @r = @a.map({ my $z := $_; $z++; $_ := $g; $_++; $_ }); say @a, @r, $g';
}

{
    @out = ();
    my @a=1,2; my $g=7; my @r = @a.map({ $_++; $_ := $g; $_++; $_ }); out @a, @r, $g;
    is @out.join('~'), '[2 3][8 9]9', 'my @a=1,2; my $g=7; my @r = @a.map({ $_++; $_ := $g; $_++; $_ }); say @a, @r, $g';
}

{
    @out = ();
    my int @a=1,2; my $g=7; my @r = @a.map({ $_ := $g; $_++; $_ }); out @a, @r, $g;
    is @out.join('~'), '[1 2][8 9]9', 'my int @a=1,2; my $g=7; my @r = @a.map({ $_ := $g; $_++; $_ }); say @a, @r, $g';
}

{
    @out = ();
    my int @a=1,2; my @r = @a.map({ my $y := $_; $y++; $_ }); out @a, @r;
    is @out.join('~'), '[2 3][2 3]', 'my int @a=1,2; my @r = @a.map({ my $y := $_; $y++; $_ }); say @a, @r';
}

{
    @out = ();
    { my @a = 1, 2; my $g = 7; sub st(\x) { x = x + 10 }; my @r = @a.map({ $_ := $g; st($_) }); out @r, $g; out @a };
    is @out.join('~'), '[17 27]27~[1 2]', '{ my @a = 1, 2; my $g = 7; sub st(\\x) { x = x + 10 }; my @r = @a.map({ $_ := $g; st($_) }); say @r, ';
}

{
    @out = ();
    { my @a = 1, 2; my $g = 7; sub st(\x) { x = x + 10 }; my @r = @a.map({ $_ := $g; st($_); 1 }); out @r, $g; out @a };
    is @out.join('~'), '[1 1]27~[1 2]', '{ my @a = 1, 2; my $g = 7; sub st(\\x) { x = x + 10 }; my @r = @a.map({ $_ := $g; st($_); 1 }); say @';
}

{
    @out = ();
    { my @a = 1, 2; my $g = 7; my @r = @a.map({ $_ := $g; $_++; 1 }); out $g; out @a };
    is @out.join('~'), '9~[1 2]', '{ my @a = 1, 2; my $g = 7; my @r = @a.map({ $_ := $g; $_++; 1 }); say $g; say @a }';
}

{
    @out = ();
    { my $g = 7; sub st(\x) { my $y := x; $y++ }; my @r = (1,2).map({ $_ := $g; st($_); 1 }); out $g };
    is @out.join('~'), '9', '{ my $g = 7; sub st(\\x) { my $y := x; $y++ }; my @r = (1,2).map({ $_ := $g; st($_); 1 }); say $g }';
}

{
    @out = ();
    sub f { my $g = 7; sub st(\x) { my $y := x; $y++ }; my @r = (1,2).map({ $_ := $g; st($_); 1 }); out $g }; f;
    is @out.join('~'), '9', 'sub f { my $g = 7; sub st(\\x) { my $y := x; $y++ }; my @r = (1,2).map({ $_ := $g; st($_); 1 }); say ';
}

{
    @out = ();
    sub f { my $g = 7; my @r = (1,2).grep({ $_ := $g; $_++; 1 }); out $g }; f;
    is @out.join('~'), '9', 'sub f { my $g = 7; my @r = (1,2).grep({ $_ := $g; $_++; 1 }); say $g }; f';
}

{
    @out = ();
    { my $g = 7; sub st(\x) { x++ }; my @r = (1,2).map({ $_ := $g; st($_); 1 }); out $g };
    is @out.join('~'), '9', '{ my $g = 7; sub st(\\x) { x++ }; my @r = (1,2).map({ $_ := $g; st($_); 1 }); say $g }';
}

{
    @out = ();
    { my $g = 7; my @r = (1,2).map({ $_ := $g; my $y := $_; $y++; 1 }); out $g };
    is @out.join('~'), '9', '{ my $g = 7; my @r = (1,2).map({ $_ := $g; my $y := $_; $y++; 1 }); say $g }';
}

{
    @out = ();
    { my $g = 7; sub st(\x) { my $y := x; $y++ }; my &b = { $_ := $g; st($_); 1 }; b(1); out $g };
    is @out.join('~'), '8', '{ my $g = 7; sub st(\\x) { my $y := x; $y++ }; my &b = { $_ := $g; st($_); 1 }; b(1); say $g }';
}

{
    @out = ();
    { my $g = 7; sub st(\x) { my $y := x; $y++ }; my &b = { st($g); 1 }; b(1); out $g };
    is @out.join('~'), '8', '{ my $g = 7; sub st(\\x) { my $y := x; $y++ }; my &b = { st($g); 1 }; b(1); say $g }';
}

{
    @out = ();
    { my $g = 7; sub st(\x) { my $y := x; $y++ }; my &b = { my $h := $g; st($h); 1 }; b(1); out $g };
    is @out.join('~'), '8', '{ my $g = 7; sub st(\\x) { my $y := x; $y++ }; my &b = { my $h := $g; st($h); 1 }; b(1); say $g }';
}

{
    @out = ();
    { my $g = 7; sub st($x is raw) { my $y := $x; $y++ }; my &b = { $_ := $g; st($_); 1 }; b(1); out $g };
    is @out.join('~'), '8', '{ my $g = 7; sub st($x is raw) { my $y := $x; $y++ }; my &b = { $_ := $g; st($_); 1 }; b(1); say $g ';
}

{
    @out = ();
    { my $g = 7; my &b = { $_ := $g; my $y := $_; $y++; 1 }; b(1); out $g };
    is @out.join('~'), '8', '{ my $g = 7; my &b = { $_ := $g; my $y := $_; $y++; 1 }; b(1); say $g }';
}

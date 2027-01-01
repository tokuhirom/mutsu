use Test;

# A raw parameter given the topic of a .map writes the element, also below a given and in a default; -> $_ only reads it.

plan 103;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    sub st(\x) { .++ given x }; my @i = 1, 2; out @i.map({ my $f = { $_ }; st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[2 3]', 'sub st(\\x) { .++ given x }; my @i = 1, 2; say @i.map({ my $f = { $_ }; st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { given x { $_ = 8 } }; my @i = 1, 2; out @i.map({ my $f = { $_ }; st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[8 8]', 'sub st(\\x) { given x { $_ = 8 } }; my @i = 1, 2; say @i.map({ my $f = { $_ }; st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { given x { $_ = 8 } }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[8 8]', 'sub st(\\x) { given x { $_ = 8 } }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { with x { $_ = 8 } }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[8 8]', 'sub st(\\x) { with x { $_ = 8 } }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { .++ with x }; my @i = 1, 2; out @i.map({ my $f = { $_ }; st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[2 3]', 'sub st(\\x) { .++ with x }; my @i = 1, 2; say @i.map({ my $f = { $_ }; st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { .++ for x }; my @i = 1, 2; out @i.map({ my $f = { $_ }; st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[2 3]', 'sub st(\\x) { .++ for x }; my @i = 1, 2; say @i.map({ my $f = { $_ }; st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { .++ for x }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[2 3]', 'sub st(\\x) { .++ for x }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { for x { $_ = 8 } }; my @i = 1, 2; out @i.map({ my $f = { $_ }; st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[8 8]', 'sub st(\\x) { for x { $_ = 8 } }; my @i = 1, 2; say @i.map({ my $f = { $_ }; st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { given x -> $y is rw { $y = 8 } }; my @i = 1, 2; out @i.map({ my $f = { $_ }; st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[8 8]', 'sub st(\\x) { given x -> $y is rw { $y = 8 } }; my @i = 1, 2; say @i.map({ my $f = { $_ }; st($_); 1 ';
}

{
    @out = ();
    sub st(\x) { given x -> \y { y = 8 } }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[8 8]', 'sub st(\\x) { given x -> \\y { y = 8 } }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { if x -> \y { y = 8 } }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[8 8]', 'sub st(\\x) { if x -> \\y { y = 8 } }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st2(\x, $b = (x = 5)) { $b }; my @i = 1, 2; out @i.map({ (1, 2).map({ $_ }).eager; st2($_) }); out @i;
    is @out.join('~'), '(5 5)~[5 5]', 'sub st2(\\x, $b = (x = 5)) { $b }; my @i = 1, 2; say @i.map({ (1, 2).map({ $_ }).eager; st2($_) }); s';
}

{
    @out = ();
    sub st2(\x, $b = (x = 5)) { $b }; my @i = 1, 2; out @i.map({ st2($_) }); out @i;
    is @out.join('~'), '(5 5)~[5 5]', 'sub st2(\\x, $b = (x = 5)) { $b }; my @i = 1, 2; say @i.map({ st2($_) }); say @i';
}

{
    @out = ();
    sub st2(\x, $b = x++) { $b }; my @i = 1, 2; out @i.map({ st2($_) }); out @i;
    is @out.join('~'), '(1 2)~[2 3]', 'sub st2(\\x, $b = x++) { $b }; my @i = 1, 2; say @i.map({ st2($_) }); say @i';
}

{
    @out = ();
    sub st2(\x, :$b = (x = 5)) { $b }; my @i = 1, 2; out @i.map({ st2($_) }); out @i;
    is @out.join('~'), '(5 5)~[5 5]', 'sub st2(\\x, :$b = (x = 5)) { $b }; my @i = 1, 2; say @i.map({ st2($_) }); say @i';
}

{
    @out = ();
    sub st(\x) { given x { s/./z/ } }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[z z]', 'sub st(\\x) { given x { s/./z/ } }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { { $_ = 3 }(x) }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[3 3]', 'sub st(\\x) { { $_ = 3 }(x) }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { -> \y { y = 3 }(x) }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[3 3]', 'sub st(\\x) { -> \\y { y = 3 }(x) }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { (x,).map({ $_ = 3 }).eager }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[3 3]', 'sub st(\\x) { (x,).map({ $_ = 3 }).eager }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { .=succ given x }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[2 3]', 'sub st(\\x) { .=succ given x }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { ($_ = 4) given x }; my @i = 1, 2; out @i.grep({ st($_); 1 }); out @i;
    is @out.join('~'), '(4 4)~[4 4]', 'sub st(\\x) { ($_ = 4) given x }; my @i = 1, 2; say @i.grep({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { ($_ = 4) given x }; my @i = 1, 2; out @i.first({ st($_); 0 }); out @i;
    is @out.join('~'), 'Nil~[4 4]', 'sub st(\\x) { ($_ = 4) given x }; my @i = 1, 2; say @i.first({ st($_); 0 }); say @i';
}

{
    @out = ();
    sub st(\x) { (x) = 4 }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[4 4]', 'sub st(\\x) { (x) = 4 }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { (x, my $) = 4,5 }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[4 4]', 'sub st(\\x) { (x, my $) = 4,5 }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { swp(x) }; sub swp(\y) { given y { $_ = 6 } }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[6 6]', 'sub st(\\x) { swp(x) }; sub swp(\\y) { given y { $_ = 6 } }; my @i = 1, 2; say @i.map({ st($_); 1 }); ';
}

{
    @out = ();
    sub st(\x) { given 1 { given x { $_ = 6 } } }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[6 6]', 'sub st(\\x) { given 1 { given x { $_ = 6 } } }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { my $y := x; $y = 9 }; my @i = 1, 2; out @i.grep(-> $_ { try st($_); 1 }); out @i;
    is @out.join('~'), '(1 2)~[1 2]', 'sub st(\\x) { my $y := x; $y = 9 }; my @i = 1, 2; say @i.grep(-> $_ { try st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { my $y := x; $y = 9 }; my @i = 1, 2; out @i.map(-> $_ { try st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[1 2]', 'sub st(\\x) { my $y := x; $y = 9 }; my @i = 1, 2; say @i.map(-> $_ { try st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { x = 9 }; my @i = 1, 2; out @i.map(-> $_ { try st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[1 2]', 'sub st(\\x) { x = 9 }; my @i = 1, 2; say @i.map(-> $_ { try st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { x = 9 }; my @i = 1, 2; out @i.first(-> $_ { try st($_); 0 }); out @i;
    is @out.join('~'), 'Nil~[1 2]', 'sub st(\\x) { x = 9 }; my @i = 1, 2; say @i.first(-> $_ { try st($_); 0 }); say @i';
}

{
    @out = ();
    my @i = 1, 2; out @i.map(-> $_ { try $_++; 1 }); out @i;
    is @out.join('~'), '(1 1)~[1 2]', 'my @i = 1, 2; say @i.map(-> $_ { try $_++; 1 }); say @i';
}

{
    @out = ();
    my @i = 1, 2; out @i.map(-> $_ { try $_ = 5; 1 }); out @i;
    is @out.join('~'), '(1 1)~[1 2]', 'my @i = 1, 2; say @i.map(-> $_ { try $_ = 5; 1 }); say @i';
}

{
    @out = ();
    my @i = 1, 2; out @i.grep(-> $_ { try $_ = 5; 1 }); out @i;
    is @out.join('~'), '(1 2)~[1 2]', 'my @i = 1, 2; say @i.grep(-> $_ { try $_ = 5; 1 }); say @i';
}

{
    @out = ();
    my @i = 1, 2; out @i.map(-> $_ is rw { $_++; 1 }); out @i;
    is @out.join('~'), '(1 1)~[2 3]', 'my @i = 1, 2; say @i.map(-> $_ is rw { $_++; 1 }); say @i';
}

{
    @out = ();
    my @i = 1, 2; out @i.map(-> $_ is raw { $_++; 1 }); out @i;
    is @out.join('~'), '(1 1)~[2 3]', 'my @i = 1, 2; say @i.map(-> $_ is raw { $_++; 1 }); say @i';
}

{
    @out = ();
    my @i = 1, 2; out @i.map(-> $_ is copy { $_++; $_ }); out @i;
    is @out.join('~'), '(2 3)~[1 2]', 'my @i = 1, 2; say @i.map(-> $_ is copy { $_++; $_ }); say @i';
}

{
    @out = ();
    my @i = 1, 2; out @i.map(<-> $_ { $_++; 1 }); out @i;
    is @out.join('~'), '(1 1)~[2 3]', 'my @i = 1, 2; say @i.map(<-> $_ { $_++; 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { x = 9 }; my @i = 1, 2; out @i.map(<-> $_ { st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[9 9]', 'sub st(\\x) { x = 9 }; my @i = 1, 2; say @i.map(<-> $_ { st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { x = 9 }; my @i = 1, 2; out @i.map(-> $_ is rw { st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[9 9]', 'sub st(\\x) { x = 9 }; my @i = 1, 2; say @i.map(-> $_ is rw { st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { x = 9 }; my @i = 1, 2; out @i.map(-> $_ is raw { st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[9 9]', 'sub st(\\x) { x = 9 }; my @i = 1, 2; say @i.map(-> $_ is raw { st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { x = 9 }; my @i = 1, 2; out @i.map(-> $_ is copy { st($_); $_ }); out @i;
    is @out.join('~'), '(9 9)~[1 2]', 'sub st(\\x) { x = 9 }; my @i = 1, 2; say @i.map(-> $_ is copy { st($_); $_ }); say @i';
}

{
    @out = ();
    sub st(\x) { x = 9 }; my @i = 1, 2; for @i -> $_ { try st($_) }; out @i;
    is @out.join('~'), '[1 2]', 'sub st(\\x) { x = 9 }; my @i = 1, 2; for @i -> $_ { try st($_) }; say @i';
}

{
    @out = ();
    my @i = 1, 2; for @i -> $_ { try $_++ }; out @i;
    is @out.join('~'), '[1 2]', 'my @i = 1, 2; for @i -> $_ { try $_++ }; say @i';
}

{
    @out = ();
    sub f($_) { try $_++ }; my @i = 1, 2; @i.map(&f).eager; out @i;
    is @out.join('~'), '[1 2]', 'sub f($_) { try $_++ }; my @i = 1, 2; @i.map(&f).eager; say @i';
}

{
    @out = ();
    sub f($_) { try $_++ }; my @i = 1, 2; f(@i[0]); out @i;
    is @out.join('~'), '[1 2]', 'sub f($_) { try $_++ }; my @i = 1, 2; f(@i[0]); say @i';
}

{
    @out = ();
    sub st(\x) { my $b = (x = 5); $b }; my @i = 1, 2; out @i.map({ st($_) }); out @i;
    is @out.join('~'), '(5 5)~[5 5]', 'sub st(\\x) { my $b = (x = 5); $b }; my @i = 1, 2; say @i.map({ st($_) }); say @i';
}

{
    @out = ();
    sub st(\x) { my $b = (x = 5); $b }; my @i = 1, 2; out @i.map({ my $f = {$_}; st($_) }); out @i;
    is @out.join('~'), '(5 5)~[5 5]', 'sub st(\\x) { my $b = (x = 5); $b }; my @i = 1, 2; say @i.map({ my $f = {$_}; st($_) }); say @i';
}

{
    @out = ();
    sub st(\x) { given x { my $b = ($_ = 5) } }; my @i = 1, 2; out @i.map({ st($_) }); out @i;
    is @out.join('~'), '(5 5)~[5 5]', 'sub st(\\x) { given x { my $b = ($_ = 5) } }; my @i = 1, 2; say @i.map({ st($_) }); say @i';
}

{
    @out = ();
    sub st(\x) { given x { foo($_) } }; sub foo(\y) { y = 4 }; my @i = 1, 2; out @i.map({ st($_) }); out @i;
    is @out.join('~'), '(4 4)~[4 4]', 'sub st(\\x) { given x { foo($_) } }; sub foo(\\y) { y = 4 }; my @i = 1, 2; say @i.map({ st($_) }); say';
}

{
    @out = ();
    sub st(\x) { given x { .=succ } }; my @i = 1, 2; out @i.map({ st($_) }); out @i;
    is @out.join('~'), '(2 3)~[2 3]', 'sub st(\\x) { given x { .=succ } }; my @i = 1, 2; say @i.map({ st($_) }); say @i';
}

{
    @out = ();
    sub st(\x) { given x { $_ += 2 } }; my @i = 1, 2; out @i.map({ st($_) }); out @i;
    is @out.join('~'), '(3 4)~[3 4]', 'sub st(\\x) { given x { $_ += 2 } }; my @i = 1, 2; say @i.map({ st($_) }); say @i';
}

{
    @out = ();
    sub st(\x) { given x { $_ min= 0 } }; my @i = 1, 2; out @i.map({ st($_) }); out @i;
    is @out.join('~'), '(0 0)~[0 0]', 'sub st(\\x) { given x { $_ min= 0 } }; my @i = 1, 2; say @i.map({ st($_) }); say @i';
}

{
    @out = ();
    sub st(\x) { given x { ($_, my $b) = 7, 8 } }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[7 7]', 'sub st(\\x) { given x { ($_, my $b) = 7, 8 } }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { given x { $_ //= 7 } }; my @i = Any, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[7 2]', 'sub st(\\x) { given x { $_ //= 7 } }; my @i = Any, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { given x { .push(3) } }; my @i = [1], [2]; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[[1 3] [2 3]]', 'sub st(\\x) { given x { .push(3) } }; my @i = [1], [2]; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { given x { .[0] = 3 } }; my @i = [1], [2]; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[[3] [3]]', 'sub st(\\x) { given x { .[0] = 3 } }; my @i = [1], [2]; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { given x { $_ = [3] } }; my @i = [1], [2]; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[[3] [3]]', 'sub st(\\x) { given x { $_ = [3] } }; my @i = [1], [2]; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { given x { $_ = 3 if $_ == 1 } }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[3 2]', 'sub st(\\x) { given x { $_ = 3 if $_ == 1 } }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { given x { when 1 { $_ = 5 }; default { $_ = 6 } } }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[5 6]', 'sub st(\\x) { given x { when 1 { $_ = 5 }; default { $_ = 6 } } }; my @i = 1, 2; say @i.map({ st($_);';
}

{
    @out = ();
    sub st(\x) { with x { .++ } else { 1 } }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[2 3]', 'sub st(\\x) { with x { .++ } else { 1 } }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { .++ without x }; my @i = Int, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[1 2]', 'sub st(\\x) { .++ without x }; my @i = Int, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st($x is raw) { given $x { $_ = 8 } }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[8 8]', 'sub st($x is raw) { given $x { $_ = 8 } }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st($x is raw, $b = ($x = 8)) { 1 }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[8 8]', 'sub st($x is raw, $b = ($x = 8)) { 1 }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st($x is rw, $b = ($x = 8)) { 1 }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[8 8]', 'sub st($x is rw, $b = ($x = 8)) { 1 }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st($x is rw) { given $x { $_ = 8 } }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[8 8]', 'sub st($x is rw) { given $x { $_ = 8 } }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    my class A { method st(\x) { given x { $_ = 8 } } }; my @i = 1, 2; out @i.map({ A.st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[8 8]', 'my class A { method st(\\x) { given x { $_ = 8 } } }; my @i = 1, 2; say @i.map({ A.st($_); 1 }); say ';
}

{
    @out = ();
    my class A { method st(\x, $b = (x = 8)) { 1 } }; my @i = 1, 2; out @i.map({ A.st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[8 8]', 'my class A { method st(\\x, $b = (x = 8)) { 1 } }; my @i = 1, 2; say @i.map({ A.st($_); 1 }); say @i';
}

{
    @out = ();
    multi st(Int \x) { given x { $_ = 8 } }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[8 8]', 'multi st(Int \\x) { given x { $_ = 8 } }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(Int \x) { given x { $_ = 8 } }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[8 8]', 'sub st(Int \\x) { given x { $_ = 8 } }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    my &st = -> \x { given x { $_ = 8 } }; my @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[8 8]', 'my &st = -> \\x { given x { $_ = 8 } }; my @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { given x { $_ = 8 } }; my Int @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[8 8]', 'sub st(\\x) { given x { $_ = 8 } }; my Int @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { given x { try $_ = "a" } }; my Int @i = 1, 2; out @i.map({ st($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[1 2]', 'sub st(\\x) { given x { try $_ = "a" } }; my Int @i = 1, 2; say @i.map({ st($_); 1 }); say @i';
}

{
    @out = ();
    sub st(\x) { given x { $_ = 8 } }; my %h = a => 1; out %h.values.map({ st($_); 1 }); out %h;
    is @out.join('~'), '(1)~{a => 8}', 'sub st(\\x) { given x { $_ = 8 } }; my %h = a => 1; say %h.values.map({ st($_); 1 }); say %h';
}

{
    @out = ();
    sub st(\x) { given x { $_ = 8 } }; my @i = 1, 2; for @i { st($_) }; out @i;
    is @out.join('~'), '[8 8]', 'sub st(\\x) { given x { $_ = 8 } }; my @i = 1, 2; for @i { st($_) }; say @i';
}

{
    @out = ();
    sub st(\x) { given x { $_ = 8 } }; my @i = 1, 2; st(@i[0]); out @i;
    is @out.join('~'), '[8 2]', 'sub st(\\x) { given x { $_ = 8 } }; my @i = 1, 2; st(@i[0]); say @i';
}

{
    @out = ();
    my @i = 1, 2; out @i.map(-> $_, $b { try $_ = 5; 1 }); out @i;
    is @out.join('~'), '(1)~[1 2]', 'my @i = 1, 2; say @i.map(-> $_, $b { try $_ = 5; 1 }); say @i';
}

{
    @out = ();
    my @i = 1, 2; out @i.map(-> Int $_ { try $_ = 5; 1 }); out @i;
    is @out.join('~'), '(1 1)~[1 2]', 'my @i = 1, 2; say @i.map(-> Int $_ { try $_ = 5; 1 }); say @i';
}

{
    @out = ();
    my @i = 1, 2; out @i.map(sub ($_) { try $_ = 5; 1 }); out @i;
    is @out.join('~'), '(1 1)~[1 2]', 'my @i = 1, 2; say @i.map(sub ($_) { try $_ = 5; 1 }); say @i';
}

{
    @out = ();
    my @i = 1, 2; out @i.map(-> $_ { $_ * 2 }); out @i;
    is @out.join('~'), '(2 4)~[1 2]', 'my @i = 1, 2; say @i.map(-> $_ { $_ * 2 }); say @i';
}

{
    @out = ();
    my @i = 1, 2; out @i.map(-> $_ { my $x := $_; try $x = 4; 1 }); out @i;
    is @out.join('~'), '(1 1)~[1 2]', 'my @i = 1, 2; say @i.map(-> $_ { my $x := $_; try $x = 4; 1 }); say @i';
}

{
    @out = ();
    my @i = [1], [2]; out @i.map(-> $_ { .push(4); 1 }); out @i;
    is @out.join('~'), '(1 1)~[[1 4] [2 4]]', 'my @i = [1], [2]; say @i.map(-> $_ { .push(4); 1 }); say @i';
}

{
    @out = ();
    my @i = [1], [2]; out @i.map(-> $_ { .[0] = 4; 1 }); out @i;
    is @out.join('~'), '(1 1)~[[4] [4]]', 'my @i = [1], [2]; say @i.map(-> $_ { .[0] = 4; 1 }); say @i';
}

{
    @out = ();
    my @i = 1, 2; out @i.map(-> $_ { given $_ { try $_ = 4 }; 1 }); out @i;
    is @out.join('~'), '(1 1)~[1 2]', 'my @i = 1, 2; say @i.map(-> $_ { given $_ { try $_ = 4 }; 1 }); say @i';
}

{
    @out = ();
    my @i = 1, 2; out @i.map(-> $_ { for $_ { try $_ = 4 }; 1 }); out @i;
    is @out.join('~'), '(1 1)~[1 2]', 'my @i = 1, 2; say @i.map(-> $_ { for $_ { try $_ = 4 }; 1 }); say @i';
}

{
    @out = ();
    my @i = 1, 2; out @i.map(-> $_ { try .=succ; 1 }); out @i;
    is @out.join('~'), '(1 1)~[1 2]', 'my @i = 1, 2; say @i.map(-> $_ { try .=succ; 1 }); say @i';
}

{
    @out = ();
    my @i = <a b>; out @i.map(-> $_ { try s/./z/; 1 }); out @i;
    is @out.join('~'), '(1 1)~[a b]', 'my @i = <a b>; say @i.map(-> $_ { try s/./z/; 1 }); say @i';
}

{
    @out = ();
    my @i = 1, 2; my $r = @i.map(-> $_ { \($_) }).eager; try $r[0][0] = 3; out @i;
    is @out.join('~'), '[1 2]', 'my @i = 1, 2; my $r = @i.map(-> $_ { \\($_) }).eager; try $r[0][0] = 3; say @i';
}

{
    @out = ();
    my @i = 1, 2; my $r = @i.map(-> $_ { a => $_ }).eager; try $r[0].value = 3; out @i;
    is @out.join('~'), '[1 2]', 'my @i = 1, 2; my $r = @i.map(-> $_ { a => $_ }).eager; try $r[0].value = 3; say @i';
}

{
    @out = ();
    my @i = 1, 2; my $r = @i.map(-> $_ { $_ }).eager; try $r[0] = 3; out @i;
    is @out.join('~'), '[1 2]', 'my @i = 1, 2; my $r = @i.map(-> $_ { $_ }).eager; try $r[0] = 3; say @i';
}

{
    @out = ();
    my @i = 1, 2; out @i.sort(-> $_ { try $_ = 5; 1 }); out @i;
    is @out.join('~'), '(1 2)~[1 2]', 'my @i = 1, 2; say @i.sort(-> $_ { try $_ = 5; 1 }); say @i';
}

{
    @out = ();
    my $x = 1; out ($x,).map(-> $_ { try $_ = 5; 1 }); out $x;
    is @out.join('~'), '(1)~1', 'my $x = 1; say ($x,).map(-> $_ { try $_ = 5; 1 }); say $x';
}

{
    @out = ();
    my $x = 1; out (1, 2).map(-> $_ { try $_ = 5; 1 }); out $x;
    is @out.join('~'), '(1 1)~1', 'my $x = 1; say (1, 2).map(-> $_ { try $_ = 5; 1 }); say $x';
}

{
    @out = ();
    my %h = a=>1; out %h.values.map(-> $_ { try $_ = 5; 1 }); out %h;
    is @out.join('~'), '(1)~{a => 1}', 'my %h = a=>1; say %h.values.map(-> $_ { try $_ = 5; 1 }); say %h';
}

{
    @out = ();
    my @i = 1, 2; out @i.first(-> $_ { try $_ = 5; 0 }); out @i;
    is @out.join('~'), 'Nil~[1 2]', 'my @i = 1, 2; say @i.first(-> $_ { try $_ = 5; 0 }); say @i';
}

{
    @out = ();
    my @i = 1, 2; out @i.grep(-> $_ { $_ > 1 }); out @i;
    is @out.join('~'), '(2)~[1 2]', 'my @i = 1, 2; say @i.grep(-> $_ { $_ > 1 }); say @i';
}

{
    @out = ();
    my @i = 1, 2; @i.grep(-> $_ { $_ > 1 })[0] = 9; out @i;
    is @out.join('~'), '[1 9]', 'my @i = 1, 2; @i.grep(-> $_ { $_ > 1 })[0] = 9; say @i';
}

{
    @out = ();
    sub st2(\x, $b = (x = 5)) { 1 }; my @i = 1, 2; out @i.map({ st2($_) }); out @i;
    is @out.join('~'), '(1 1)~[5 5]', 'sub st2(\\x, $b = (x = 5)) { 1 }; my @i = 1, 2; say @i.map({ st2($_) }); say @i';
}

{
    @out = ();
    sub st2(\x, $b = (x = 5)) { 1 }; my @i = 1, 2; out @i.map({ st2($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[5 5]', 'sub st2(\\x, $b = (x = 5)) { 1 }; my @i = 1, 2; say @i.map({ st2($_); 1 }); say @i';
}

{
    @out = ();
    sub st2(\x, $b = (x = 5)) { $b }; my @i = 1, 2; out @i.map({ st2($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[5 5]', 'sub st2(\\x, $b = (x = 5)) { $b }; my @i = 1, 2; say @i.map({ st2($_); 1 }); say @i';
}

{
    @out = ();
    sub st2(\x, $b = (x = 5)) { 1 }; my $i = 1; out st2($i); out $i;
    is @out.join('~'), '1~5', 'sub st2(\\x, $b = (x = 5)) { 1 }; my $i = 1; say st2($i); say $i';
}

{
    @out = ();
    sub st2(\x, $b = x++) { 1 }; my @i = 1, 2; out @i.map({ st2($_); 1 }); out @i;
    is @out.join('~'), '(1 1)~[2 3]', 'sub st2(\\x, $b = x++) { 1 }; my @i = 1, 2; say @i.map({ st2($_); 1 }); say @i';
}

{
    @out = ();
    sub foo(\y) { y = 4 }; sub st(\x) { given x { foo($_) } }; my @i = 1, 2; out @i.map({ st($_) }); out @i;
    is @out.join('~'), '(4 4)~[4 4]', 'sub foo(\\y) { y = 4 }; sub st(\\x) { given x { foo($_) } }; my @i = 1, 2; say @i.map({ st($_) }); say';
}

{
    @out = ();
    sub foo(\y) { y = 4 }; sub st(\x) { given x { foo($_); 1 } }; my @i = 1, 2; out @i.map({ st($_) }); out @i;
    is @out.join('~'), '(1 1)~[4 4]', 'sub foo(\\y) { y = 4 }; sub st(\\x) { given x { foo($_); 1 } }; my @i = 1, 2; say @i.map({ st($_) }); ';
}

use Test;

# A loop over the elements a routine handed on (sub f { |@a }) runs natively; each turn still reads what its element holds then.

plan 22;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..40; my $x := @a[30]; my $s = 0; for f(@a) { $x = 100; $s += $_ }; out $s, " ", @a[30];
    is @out.join('~'), '889 100', 'sub f(@x) { |@x }; my @a = 1..40; my $x := @a[30]; my $s = 0; for f(@a) { $x = 100; $s += $_ }; say ';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..40; my $s = 0; for f(@a) { @a[39] = 1000; $s += $_ }; out $s;
    is @out.join('~'), '1780', 'sub f(@x) { |@x }; my @a = 1..40; my $s = 0; for f(@a) { @a[39] = 1000; $s += $_ }; say $s';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..40; my $s = 0; my $i = 0; for f(@a) { $i++; @a[$i] = 0 if $i < 40; $s += $_ }; out $s;
    is @out.join('~'), '1', 'sub f(@x) { |@x }; my @a = 1..40; my $s = 0; my $i = 0; for f(@a) { $i++; @a[$i] = 0 if $i < 40; $s ';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..40; my $s = 0; for f(@a) -> $v { $s += $v }; out $s;
    is @out.join('~'), '820', 'sub f(@x) { |@x }; my @a = 1..40; my $s = 0; for f(@a) -> $v { $s += $v }; say $s';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..40; my $s = 0; for f(@a) { @a.push(1) if @a < 50; $s += $_ }; out $s, " ", +@a;
    is @out.join('~'), '820 50', 'sub f(@x) { |@x }; my @a = 1..40; my $s = 0; for f(@a) { @a.push(1) if @a < 50; $s += $_ }; say $s, ';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = <a b a c> xx 10; @a = @a.flat; my %h; for f(@a) { %h{$_}++ }; out %h;
    is @out.join('~'), '{a b a c => 10}', 'sub f(@x) { |@x }; my @a = <a b a c> xx 10; @a = @a.flat; my %h; for f(@a) { %h{$_}++ }; say %h';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = <a b a c a b a c a b a c a b a c a b>; my %h; for f(@a) -> $w { %h{$w}++ }; out %h;
    is @out.join('~'), '{a => 9, b => 5, c => 4}', 'sub f(@x) { |@x }; my @a = <a b a c a b a c a b a c a b a c a b>; my %h; for f(@a) -> $w { %h{$w}++ ';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..40; @a[20] = "5"; my $s = 0; for f(@a) { $s += $_ }; out $s;
    is @out.join('~'), '804', 'sub f(@x) { |@x }; my @a = 1..40; @a[20] = "5"; my $s = 0; for f(@a) { $s += $_ }; say $s';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..40; @a[20] = 2**70; my $s = 0; for f(@a) { $s += $_ }; out $s;
    is @out.join('~'), '1180591620717411304223', 'sub f(@x) { |@x }; my @a = 1..40; @a[20] = 2**70; my $s = 0; for f(@a) { $s += $_ }; say $s';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..40; my $s = 0; for f(@a) { last if $_ > 20; $s += $_ }; out $s;
    is @out.join('~'), '210', 'sub f(@x) { |@x }; my @a = 1..40; my $s = 0; for f(@a) { last if $_ > 20; $s += $_ }; say $s';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..40; for f(@a) { $_++ }; out @a.sum;
    is @out.join('~'), '860', 'sub f(@x) { |@x }; my @a = 1..40; for f(@a) { $_++ }; say @a.sum';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..40; my $s = 0; for f(@a) -> $v is copy { $v++; $s += $v }; out $s, " ", @a.sum;
    is @out.join('~'), '860 820', 'sub f(@x) { |@x }; my @a = 1..40; my $s = 0; for f(@a) -> $v is copy { $v++; $s += $v }; say $s, " "';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..400; my $s = 0; my $y := @a[399]; for f(@a) { $s += $_; $y++ if $_ %% 2 }; out $s, " ", $y;
    is @out.join('~'), '80399 599', 'sub f(@x) { |@x }; my @a = 1..400; my $s = 0; my $y := @a[399]; for f(@a) { $s += $_; $y++ if $_ %% ';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..40; my @b := @a; my $s = 0; for f(@a) { @b[$_] = 1 if $_ < 40; $s += $_ }; out $s;
    is @out.join('~'), '420', 'sub f(@x) { |@x }; my @a = 1..40; my @b := @a; my $s = 0; for f(@a) { @b[$_] = 1 if $_ < 40; $s += $';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..40; my %h; %h<k> := @a[35]; my $s = 0; for f(@a) { %h<k> = 500; $s += $_ }; out $s;
    is @out.join('~'), '1284', 'sub f(@x) { |@x }; my @a = 1..40; my %h; %h<k> := @a[35]; my $s = 0; for f(@a) { %h<k> = 500; $s += ';
}

{
    @out = ();
    sub f(@x) { |@x }; my Int @a = 1..40; my int $s = 0; for f(@a) { $s += $_ }; out $s;
    is @out.join('~'), '820', 'sub f(@x) { |@x }; my Int @a = 1..40; my int $s = 0; for f(@a) { $s += $_ }; say $s';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a; @a[20] = 3; my $s = 0; for f(@a) { $s += $_ // 1 }; out $s;
    is @out.join('~'), '23', 'sub f(@x) { |@x }; my @a; @a[20] = 3; my $s = 0; for f(@a) { $s += $_ // 1 }; say $s';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..40; my $s = 0; my $x := @a[30]; my &c = { $x }; for f(@a) { $x = 100; $s += $_ }; out $s, c();
    is @out.join('~'), '889100', 'sub f(@x) { |@x }; my @a = 1..40; my $s = 0; my $x := @a[30]; my &c = { $x }; for f(@a) { $x = 100; ';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..40; sub g { my $s = 0; my $x := @a[30]; for f(@a) { $x = $x + 1; $s += $_ }; $s }; out g(); out g();
    is @out.join('~'), '851~891', 'sub f(@x) { |@x }; my @a = 1..40; sub g { my $s = 0; my $x := @a[30]; for f(@a) { $x = $x + 1; $s +=';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..40; my $x := @a[30]; sub g { my $s = 0;  for f(@a) { $x = 100; $s += $_ }; $s }; out g(); out g();
    is @out.join('~'), '889~889', 'sub f(@x) { |@x }; my @a = 1..40; my $x := @a[30]; sub g { my $s = 0;  for f(@a) { $x = 100; $s += $';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..40; my $x = 1; @a[30] := $x; my $s = 0; for f(@a) { $x++; $s += $_ }; out $s;
    is @out.join('~'), '821', 'sub f(@x) { |@x }; my @a = 1..40; my $x = 1; @a[30] := $x; my $s = 0; for f(@a) { $x++; $s += $_ }; ';
}

{
    @out = ();
    sub f(@x) { |@x }; my @a = 1..40; my $s = 0; for f(@a) -> $v { @a[35] = 0; $s += $v }; out $s;
    is @out.join('~'), '784', 'sub f(@x) { |@x }; my @a = 1..40; my $s = 0; for f(@a) -> $v { @a[35] = 0; $s += $v }; say $s';
}

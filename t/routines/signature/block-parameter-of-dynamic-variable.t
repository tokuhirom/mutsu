use Test;

# A block's parameter that takes a container binds to the one of a dynamic variable.

plan 26;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my $*d = 1; given $*d -> $x is rw { $x = 5 }; out $*d;
    is @out.join('~'), '5', 'my $*d = 1; given $*d -> $x is rw { $x = 5 }; say $*d';
}

{
    @out = ();
    my $*d = 1; given $*d -> $x is raw { $x = 5 }; out $*d;
    is @out.join('~'), '5', 'my $*d = 1; given $*d -> $x is raw { $x = 5 }; say $*d';
}

{
    @out = ();
    my $*d = 1; given $*d -> \x { x = 5 }; out $*d;
    is @out.join('~'), '5', 'my $*d = 1; given $*d -> \\x { x = 5 }; say $*d';
}

{
    @out = ();
    my $*d = 1; given $*d { $_ = 5 }; out $*d;
    is @out.join('~'), '5', 'my $*d = 1; given $*d { $_ = 5 }; say $*d';
}

{
    @out = ();
    my $*d = 1; with $*d -> $x is raw { $x = 5 }; out $*d;
    is @out.join('~'), '5', 'my $*d = 1; with $*d -> $x is raw { $x = 5 }; say $*d';
}

{
    @out = ();
    my $*d = 1; if $*d -> $x is raw { $x = 5 }; out $*d;
    is @out.join('~'), '5', 'my $*d = 1; if $*d -> $x is raw { $x = 5 }; say $*d';
}

{
    @out = ();
    my $*d = 1; for $*d -> $x is raw { $x = 5 }; out $*d;
    is @out.join('~'), '5', 'my $*d = 1; for $*d -> $x is raw { $x = 5 }; say $*d';
}

{
    @out = ();
    my $*d = 1; sub f($x is raw) { $x = 5 }; f($*d); out $*d;
    is @out.join('~'), '5', 'my $*d = 1; sub f($x is raw) { $x = 5 }; f($*d); say $*d';
}

{
    @out = ();
    my $*d = 1; -> $x is raw { $x = 5 }($*d); out $*d;
    is @out.join('~'), '5', 'my $*d = 1; -> $x is raw { $x = 5 }($*d); say $*d';
}

{
    @out = ();
    my $*a = 1; with $*a -> $x is rw { $x = 2; $x := 7 }; out $*a;
    is @out.join('~'), '2', 'my $*a = 1; with $*a -> $x is rw { $x = 2; $x := 7 }; say $*a';
}

{
    @out = ();
    my $*a = 1; if $*a -> $x is rw { $x = 2; $x := 7 }; out $*a;
    is @out.join('~'), '2', 'my $*a = 1; if $*a -> $x is rw { $x = 2; $x := 7 }; say $*a';
}

{
    @out = ();
    our $a = 1; given $a -> $x is rw { $x = 2; $x := 7 }; out $a;
    is @out.join('~'), '2', 'our $a = 1; given $a -> $x is rw { $x = 2; $x := 7 }; say $a';
}

{
    @out = ();
    our $a = 1; given $a -> $x is raw { $x = 2 }; out $a;
    is @out.join('~'), '2', 'our $a = 1; given $a -> $x is raw { $x = 2 }; say $a';
}

{
    @out = ();
    my @a = 1,2; given @a[0] -> $x is rw { $x = 2; $x := 7 }; out @a;
    is @out.join('~'), '[2 2]', 'my @a = 1,2; given @a[0] -> $x is rw { $x = 2; $x := 7 }; say @a';
}

{
    @out = ();
    my $*d = 1; sub g { given $*d -> $x is raw { $x = 5 } }; g; out $*d;
    is @out.join('~'), '5', 'my $*d = 1; sub g { given $*d -> $x is raw { $x = 5 } }; g; say $*d';
}

{
    @out = ();
    my $*d = 1; sub g { given $*d { $_ = 5 } }; g; out $*d;
    is @out.join('~'), '5', 'my $*d = 1; sub g { given $*d { $_ = 5 } }; g; say $*d';
}

{
    @out = ();
    my $*d = [1,2]; given $*d { .push(3) }; out $*d;
    is @out.join('~'), '[1 2 3]', 'my $*d = [1,2]; given $*d { .push(3) }; say $*d';
}

{
    @out = ();
    my $*d = [1,2]; given $*d -> @x { @x.push(3) }; out $*d;
    is @out.join('~'), '[1 2 3]', 'my $*d = [1,2]; given $*d -> @x { @x.push(3) }; say $*d';
}

{
    @out = ();
    my $*d = 1; my $r = do given $*d { $_ = 5; $_ }; out $*d, $r;
    is @out.join('~'), '55', 'my $*d = 1; my $r = do given $*d { $_ = 5; $_ }; say $*d, $r';
}

{
    @out = ();
    my $*d = 1; my $r = do given $*d -> $x is rw { $x = 5; $x }; out $*d, $r;
    is @out.join('~'), '55', 'my $*d = 1; my $r = do given $*d -> $x is rw { $x = 5; $x }; say $*d, $r';
}

{
    @out = ();
    my $*d = "ab"; given $*d { s/a/x/ }; out $*d;
    is @out.join('~'), 'xb', 'my $*d = "ab"; given $*d { s/a/x/ }; say $*d';
}

{
    @out = ();
    my $*d = "ab"; for 1 { given $*d { $_ ~= "c" } }; out $*d;
    is @out.join('~'), 'abc', 'my $*d = "ab"; for 1 { given $*d { $_ ~= "c" } }; say $*d';
}

{
    @out = ();
    my $*d = "ab"; $_ ~= "c" with $*d; out $*d;
    is @out.join('~'), 'abc', 'my $*d = "ab"; $_ ~= "c" with $*d; say $*d';
}

{
    @out = ();
    my $*d = "ab"; given $*d { my &c = { $_ ~= "q" }; c() }; out $*d;
    is @out.join('~'), 'abq', 'my $*d = "ab"; given $*d { my &c = { $_ ~= "q" }; c() }; say $*d';
}

{
    @out = ();
    my $*d = 3; given $*d -> $x is copy { $x = 5 }; out $*d;
    is @out.join('~'), '3', 'my $*d = 3; given $*d -> $x is copy { $x = 5 }; say $*d';
}

{
    @out = ();
    my $*d := 3; try { given $*d { $_ = 5 } }; out $!.defined, $*d;
    is @out.join('~'), 'True3', 'my $*d := 3; try { given $*d { $_ = 5 } }; say $!.defined, $*d';
}

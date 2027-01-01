use Test;

# An assignment through .first or .AT-POS reads the matcher or the index from the variable that holds it.

plan 36;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my @z = 1,2,3; my $n = 1; @z.AT-POS($n) = 44; out @z;
    is @out.join('~'), '[1 44 3]', 'my @z = 1,2,3; my $n = 1; @z.AT-POS($n) = 44; say @z';
}

{
    @out = ();
    my @z = 1,2,3; my $n = 1; @z.AT-POS($n)++; out @z;
    is @out.join('~'), '[1 3 3]', 'my @z = 1,2,3; my $n = 1; @z.AT-POS($n)++; say @z';
}

{
    @out = ();
    my %z = a=>1; my $n = "a"; %z.AT-KEY($n) = 44; out %z;
    is @out.join('~'), '{a => 44}', 'my %z = a=>1; my $n = "a"; %z.AT-KEY($n) = 44; say %z';
}

{
    @out = ();
    my %z = a=>1; my $n = "b"; %z.AT-KEY($n) = 44; out %z;
    is @out.join('~'), '{a => 1, b => 44}', 'my %z = a=>1; my $n = "b"; %z.AT-KEY($n) = 44; say %z';
}

{
    @out = ();
    my @z = [1,2],; my $n = 1; @z[0].AT-POS($n) = 44; out @z;
    is @out.join('~'), '[[1 44]]', 'my @z = [1,2],; my $n = 1; @z[0].AT-POS($n) = 44; say @z';
}

{
    @out = ();
    my @z = 1,2,3; my $n = 1; @z.AT-POS($n + 1) = 44; out @z;
    is @out.join('~'), '[1 2 44]', 'my @z = 1,2,3; my $n = 1; @z.AT-POS($n + 1) = 44; say @z';
}

{
    @out = ();
    my @z = 1,2,3; my $n = "1"; @z.AT-POS($n) = 44; out @z;
    is @out.join('~'), '[1 44 3]', 'my @z = 1,2,3; my $n = "1"; @z.AT-POS($n) = 44; say @z';
}

{
    @out = ();
    my @z = 1,2,3; my $n = 1; my $a = [1,2]; $a.AT-POS($n) = 44; out $a;
    is @out.join('~'), '[1 44]', 'my @z = 1,2,3; my $n = 1; my $a = [1,2]; $a.AT-POS($n) = 44; say $a';
}

{
    @out = ();
    my $s = "abc"; my $n = 1; $s.substr-rw($n) = "zz"; out $s;
    is @out.join('~'), 'azz', 'my $s = "abc"; my $n = 1; $s.substr-rw($n) = "zz"; say $s';
}

{
    @out = ();
    my $s = "abc"; my $n = 1; my $m = 1; $s.substr-rw($n,$m) = "zz"; out $s;
    is @out.join('~'), 'azzc', 'my $s = "abc"; my $n = 1; my $m = 1; $s.substr-rw($n,$m) = "zz"; say $s';
}

{
    @out = ();
    my $p = a => my $x = 1; my $n = 1; $p.value = 4; out $p, $x;
    is @out.join('~'), 'a => 44', 'my $p = a => my $x = 1; my $n = 1; $p.value = 4; say $p, $x';
}

{
    @out = ();
    my @z = 1,2,3; my $f = { $_ > 1 }; my $v = True; try @z.first($f, :$v) = 44; out $!.defined, @z;
    is @out.join('~'), 'False[1 44 3]', 'my @z = 1,2,3; my $f = { $_ > 1 }; my $v = True; try @z.first($f, :$v) = 44; say $!.defined, @z';
}

{
    @out = ();
    my @z = 1,2,3; my $f = { $_ > 1 }; my $k = True; try @z.first($f, :$k) = 44; out $!.defined, @z;
    is @out.join('~'), 'True[1 2 3]', 'my @z = 1,2,3; my $f = { $_ > 1 }; my $k = True; try @z.first($f, :$k) = 44; say $!.defined, @z';
}

{
    @out = ();
    my @z = 1,2,3; my $f = { $_ > 1 }; my $end = False; try @z.first($f, :$end) = 44; out $!.defined, @z;
    is @out.join('~'), 'False[1 44 3]', 'my @z = 1,2,3; my $f = { $_ > 1 }; my $end = False; try @z.first($f, :$end) = 44; say $!.defined, @z';
}

{
    @out = ();
    my @z = [1, 2, 3],; my &f = { $_ }; @z[0].first(&f) = 44; out @z;
    is @out.join('~'), '[[44 2 3]]', 'my @z = [1, 2, 3],; my &f = { $_ }; @z[0].first(&f) = 44; say @z';
}

{
    @out = ();
    my $f = { $_ > 1 }; my @z = 1, 2, 3; @z.first($f) = 44; out @z;
    is @out.join('~'), '[1 44 3]', 'my $f = { $_ > 1 }; my @z = 1, 2, 3; @z.first($f) = 44; say @z';
}

{
    @out = ();
    my %h = a=>[1,2,3]; my &f = { $_ > 1 }; %h<a>.first(&f) = 44; out %h;
    is @out.join('~'), '{a => [1 44 3]}', 'my %h = a=>[1,2,3]; my &f = { $_ > 1 }; %h<a>.first(&f) = 44; say %h';
}

{
    @out = ();
    my %h = a=>[1,2,3]; my $f = { $_ > 1 }; %h<a>.first($f) = 44; out %h;
    is @out.join('~'), '{a => [1 44 3]}', 'my %h = a=>[1,2,3]; my $f = { $_ > 1 }; %h<a>.first($f) = 44; say %h';
}

{
    @out = ();
    my @z = 1,2,3; my $f = 2; @z.first($f) = 44; out @z;
    is @out.join('~'), '[1 44 3]', 'my @z = 1,2,3; my $f = 2; @z.first($f) = 44; say @z';
}

{
    @out = ();
    my @z = 1,2,3; my $f = * > 1; @z.first($f) = 44; out @z;
    is @out.join('~'), '[1 44 3]', 'my @z = 1,2,3; my $f = * > 1; @z.first($f) = 44; say @z';
}

{
    @out = ();
    my @z = 1,2,3; my &f = { $_ > 1 }; @z.first(&f) = 44; out @z;
    is @out.join('~'), '[1 44 3]', 'my @z = 1,2,3; my &f = { $_ > 1 }; @z.first(&f) = 44; say @z';
}

{
    @out = ();
    my @z = 1,2,3; my $f = { $_ > 1 }; @z.first($f)++; out @z;
    is @out.join('~'), '[1 3 3]', 'my @z = 1,2,3; my $f = { $_ > 1 }; @z.first($f)++; say @z';
}

{
    @out = ();
    my @z = 1,2,3; my $f = { $_ > 1 }; @z.first($f) += 3; out @z;
    is @out.join('~'), '[1 5 3]', 'my @z = 1,2,3; my $f = { $_ > 1 }; @z.first($f) += 3; say @z';
}

{
    @out = ();
    my @z = 1,2,3; my $f = { $_ > 1 }; @z.grep($f)[0] = 44; out @z;
    is @out.join('~'), '[1 44 3]', 'my @z = 1,2,3; my $f = { $_ > 1 }; @z.grep($f)[0] = 44; say @z';
}

{
    @out = ();
    my @z = 1,2,3; my $f = { $_ > 1 }; $_ = 4 for @z.grep($f); out @z;
    is @out.join('~'), '[1 4 4]', 'my @z = 1,2,3; my $f = { $_ > 1 }; $_ = 4 for @z.grep($f); say @z';
}

{
    @out = ();
    my @z = 1,2,3; my $f = { $_ > 1 }; my $r := @z.first($f); $r = 4; out @z;
    is @out.join('~'), '[1 4 3]', 'my @z = 1,2,3; my $f = { $_ > 1 }; my $r := @z.first($f); $r = 4; say @z';
}

{
    @out = ();
    my @z = 1,2,3; my &f = { $_ > 1 }; my $r := @z.first(&f); $r = 4; out @z;
    is @out.join('~'), '[1 4 3]', 'my @z = 1,2,3; my &f = { $_ > 1 }; my $r := @z.first(&f); $r = 4; say @z';
}

{
    @out = ();
    my @z = [1,2,3],; my &f = { $_ > 1 }; my $r := @z[0].first(&f); $r = 4; out @z;
    is @out.join('~'), '[[1 4 3]]', 'my @z = [1,2,3],; my &f = { $_ > 1 }; my $r := @z[0].first(&f); $r = 4; say @z';
}

{
    @out = ();
    my $z = [1,2,3]; my $f = { $_ > 1 }; $z.first($f) = 44; out $z;
    is @out.join('~'), '[1 44 3]', 'my $z = [1,2,3]; my $f = { $_ > 1 }; $z.first($f) = 44; say $z';
}

{
    @out = ();
    my $z = [1,2,3]; my &f = { $_ > 1 }; $z.first(&f) = 44; out $z;
    is @out.join('~'), '[1 44 3]', 'my $z = [1,2,3]; my &f = { $_ > 1 }; $z.first(&f) = 44; say $z';
}

{
    @out = ();
    my @z = 1,2,3; sub f($x) { $x > 1 }; @z.first(&f) = 44; out @z;
    is @out.join('~'), '[1 44 3]', 'my @z = 1,2,3; sub f($x) { $x > 1 }; @z.first(&f) = 44; say @z';
}

{
    @out = ();
    my @z = 1,2,3; my &f = { $_ > 9 }; try @z.first(&f) = 44; out $!.defined, @z;
    is @out.join('~'), 'True[1 2 3]', 'my @z = 1,2,3; my &f = { $_ > 9 }; try @z.first(&f) = 44; say $!.defined, @z';
}

{
    @out = ();
    my @z = 1,2,3; my $n = 1; try @z.head = 44; out @z;
    is @out.join('~'), '[44 2 3]', 'my @z = 1,2,3; my $n = 1; try @z.head = 44; say @z';
}

{
    @out = ();
    my @z = 1,2,3; my $n = 1; @z.AT-POS($n) = 44; out @z;
    is @out.join('~'), '[1 44 3]', 'my @z = 1,2,3; my $n = 1; @z.AT-POS($n) = 44; say @z';
}

{
    @out = ();
    my @z = <a b c>; my $n = rx/b/; @z.first($n) = 44; out @z;
    is @out.join('~'), '[a 44 c]', 'my @z = <a b c>; my $n = rx/b/; @z.first($n) = 44; say @z';
}

{
    @out = ();
    my @z = <a b c>; my $n = "b"; @z[0..2].first($n) = 44; out @z;
    is @out.join('~'), '[a 44 c]', 'my @z = <a b c>; my $n = "b"; @z[0..2].first($n) = 44; say @z';
}

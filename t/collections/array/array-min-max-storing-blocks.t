use Test;

# What a storing block of a list method leaves: .classify files copies, and the first value of .min/.max/.minmax is only the start value

plan 31;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my @a = 3,1,2; my $r = @a.min({ $_++ }, :k); out $r.raku; out @a.raku;
    is @out.join('~'), '$(1,)~[4, 2, 3]', 'my @a = 3,1,2; my $r = @a.min({ $_++ }, :k); say $r.raku; say @a.raku';
}

{
    @out = ();
    my @a = 3,1,2; my $r = @a.max({ $_++ }, :kv); out $r.raku; out @a.raku;
    is @out.join('~'), '$(0, 4)~[4, 2, 3]', 'my @a = 3,1,2; my $r = @a.max({ $_++ }, :kv); say $r.raku; say @a.raku';
}

{
    @out = ();
    my @a = 3,1,2; my $r = @a.reverse.max({ $_++ }, :p); out $r.raku; out @a.raku;
    is @out.join('~'), '$(2 => 4,)~[4, 2, 3]', 'my @a = 3,1,2; my $r = @a.reverse.max({ $_++ }, :p); say $r.raku; say @a.raku';
}

{
    @out = ();
    my @u; @u[2]=1; @u[3]=5; my $r = @u.max({ $_++ }, :v); out $r.raku; out @u.raku;
    is @out.join('~'), '$(6,)~[Any, Any, 2, 6]', 'my @u; @u[2]=1; @u[3]=5; my $r = @u.max({ $_++ }, :v); say $r.raku; say @u.raku';
}

{
    @out = ();
    my @a = 3,1,2; my $r = @a.min(-> $x is rw { $x *= 2; $x }); out $r.raku; out @a.raku;
    is @out.join('~'), '2~[3, 2, 4]', 'my @a = 3,1,2; my $r = @a.min(-> $x is rw { $x *= 2; $x }); say $r.raku; say @a.raku';
}

{
    @out = ();
    my @a = [1],[2]; my %c = @a.classify({ .elems }); %c{1}[0].push(5); out @a, %c;
    is @out.join('~'), '[[1 5] [2]]{1 => [[1 5] [2]]}', 'my @a = [1],[2]; my %c = @a.classify({ .elems }); %c{1}[0].push(5); say @a, %c';
}

{
    @out = ();
    my @a = [1],[2]; my %c = @a.classify({ .elems }); %c{1}[0] = 5; out @a, %c;
    is @out.join('~'), '[[1] [2]]{1 => [5 [2]]}', 'my @a = [1],[2]; my %c = @a.classify({ .elems }); %c{1}[0] = 5; say @a, %c';
}

{
    @out = ();
    my @a = "a","b"; my %c = @a.classify({ $_ ~= "z"; $_ }); out %c.sort; %c<az>[0] = 1; out @a;
    is @out.join('~'), '(az => [az] bz => [bz])~[az bz]', 'my @a = "a","b"; my %c = @a.classify({ $_ ~= "z"; $_ }); say %c.sort; %c<az>[0] = 1; say @a';
}

{
    @out = ();
    my @a = 3,1; my %c; @a.classify({ $_++ }, :into(%c)); %c{3}[0] = 77; out @a, %c.sort;
    is @out.join('~'), '[4 2](1 => [2] 3 => [77])', 'my @a = 3,1; my %c; @a.classify({ $_++ }, :into(%c)); %c{3}[0] = 77; say @a, %c.sort';
}

{
    @out = ();
    my @a = 3,1; my $r := @a.min({ $_++ }); try { $r = 9 }; out @a, $r;
    is @out.join('~'), '[3 2]2', 'my @a = 3,1; my $r := @a.min({ $_++ }); try { $r = 9 }; say @a, $r';
}

{
    @out = ();
    my @a = 1,3; my $r := @a.min({ $_ }); try { $r = 9 }; out @a, $r;
    is @out.join('~'), '[1 3]1', 'my @a = 1,3; my $r := @a.min({ $_ }); try { $r = 9 }; say @a, $r';
}

{
    @out = ();
    my @a = 1,3; my $r := @a.max({ $_++ }); @a[1] = 9; out @a, $r;
    is @out.join('~'), '[1 9]4', 'my @a = 1,3; my $r := @a.max({ $_++ }); @a[1] = 9; say @a, $r';
}

{
    @out = ();
    my @a = 1,3; my $r = [@a.max({ $_++ })]; $r[0] = 9; out @a, $r;
    is @out.join('~'), '[1 4][9]', 'my @a = 1,3; my $r = [@a.max({ $_++ })]; $r[0] = 9; say @a, $r';
}

{
    @out = ();
    my @a = 3,1,2; my %c = @a.classify({ $_++ }); %c.values[0][0] = 77; out @a.raku;
    is @out.join('~'), '[4, 2, 3]', 'my @a = 3,1,2; my %c = @a.classify({ $_++ }); %c.values[0][0] = 77; say @a.raku';
}

{
    @out = ();
    my @a = 3,1,2; my $c = @a.classify({ $_++ }); $c{3}[0] = 77; out @a.raku;
    is @out.join('~'), '[4, 2, 3]', 'my @a = 3,1,2; my $c = @a.classify({ $_++ }); $c{3}[0] = 77; say @a.raku';
}

{
    @out = ();
    my @a = 3,1,2; my %c = @a.categorize({ $_++ }); %c.values[0][0] = 77; out @a.raku;
    is @out.join('~'), '[4, 2, 3]', 'my @a = 3,1,2; my %c = @a.categorize({ $_++ }); %c.values[0][0] = 77; say @a.raku';
}

{
    @out = ();
    my @a = 3,1,2; my $c = @a.categorize({ $_++ }); $c{3}[0] = 77; out @a.raku;
    is @out.join('~'), '[4, 2, 3]', 'my @a = 3,1,2; my $c = @a.categorize({ $_++ }); $c{3}[0] = 77; say @a.raku';
}

{
    @out = ();
    my @a = 3,1,2; my %c = @a.classify(-> $x is rw { $x++ }); %c.values[0][0] = 77; out @a.raku;
    is @out.join('~'), '[4, 2, 3]', 'my @a = 3,1,2; my %c = @a.classify(-> $x is rw { $x++ }); %c.values[0][0] = 77; say @a.raku';
}

{
    @out = ();
    my @a = 3,1,2; my $c = @a.classify(-> $x is rw { $x++ }); $c{3}[0] = 77; out @a.raku;
    is @out.join('~'), '[4, 2, 3]', 'my @a = 3,1,2; my $c = @a.classify(-> $x is rw { $x++ }); $c{3}[0] = 77; say @a.raku';
}

{
    @out = ();
    my @a; @a[2]=1; @a[3]=4; my $r = @a.max({ $_++ }); out $r.raku; out @a.raku;
    is @out.join('~'), '5~[Any, Any, 1, 5]', 'my @a; @a[2]=1; @a[3]=4; my $r = @a.max({ $_++ }); say $r.raku; say @a.raku';
}

{
    @out = ();
    my @a; @a[2]=1; @a[3]=4; my $r = @a.minmax({ $_++ }); out $r.raku; out @a.raku;
    is @out.join('~'), '1..5~[Any, Any, 1, 5]', 'my @a; @a[2]=1; @a[3]=4; my $r = @a.minmax({ $_++ }); say $r.raku; say @a.raku';
}

{
    @out = ();
    my @a = 3,1,2; my $r = @a.reverse.max({ $_++ }); out $r.raku; out @a.raku;
    is @out.join('~'), '4~[4, 2, 2]', 'my @a = 3,1,2; my $r = @a.reverse.max({ $_++ }); say $r.raku; say @a.raku';
}

{
    @out = ();
    my @a = 3,1,2; my $r = @a.reverse.minmax({ $_++ }); out $r.raku; out @a.raku;
    is @out.join('~'), '2..4~[4, 2, 2]', 'my @a = 3,1,2; my $r = @a.reverse.minmax({ $_++ }); say $r.raku; say @a.raku';
}

{
    @out = ();
    my @a; @a[2]=1; @a[3]=4; my $r = @a.reverse.max({ $_++ }); out $r.raku; out @a.raku;
    is @out.join('~'), '5~[Any, Any, 2, 4]', 'my @a; @a[2]=1; @a[3]=4; my $r = @a.reverse.max({ $_++ }); say $r.raku; say @a.raku';
}

{
    @out = ();
    my @a; @a[2]=1; @a[3]=4; my $r = @a.reverse.minmax({ $_++ }); out $r.raku; out @a.raku;
    is @out.join('~'), '2..4~[Any, Any, 2, 4]', 'my @a; @a[2]=1; @a[3]=4; my $r = @a.reverse.minmax({ $_++ }); say $r.raku; say @a.raku';
}

{
    @out = ();
    my @a = 5; my $r = @a.reverse.max({ $_++ }); out $r.raku; out @a.raku;
    is @out.join('~'), '6~[5]', 'my @a = 5; my $r = @a.reverse.max({ $_++ }); say $r.raku; say @a.raku';
}

{
    @out = ();
    my @a = 5; my $r = @a.reverse.minmax({ $_++ }); out $r.raku; out @a.raku;
    is @out.join('~'), '5..5~[5]', 'my @a = 5; my $r = @a.reverse.minmax({ $_++ }); say $r.raku; say @a.raku';
}

{
    @out = ();
    my @a = 3,1,2; my $r = @a.Seq.max({ $_++ }); out $r.raku; out @a.raku;
    is @out.join('~'), '4~[3, 2, 3]', 'my @a = 3,1,2; my $r = @a.Seq.max({ $_++ }); say $r.raku; say @a.raku';
}

{
    @out = ();
    my @a = 3,1,2; my $r = @a.Seq.minmax({ $_++ }); out $r.raku; out @a.raku;
    is @out.join('~'), '2..3~[3, 2, 3]', 'my @a = 3,1,2; my $r = @a.Seq.minmax({ $_++ }); say $r.raku; say @a.raku';
}

{
    @out = ();
    my @a; @a[2]=1; @a[3]=4; my $r = @a.Seq.max({ $_++ }); out $r.raku; out @a.raku;
    is @out.join('~'), '5~[Any, Any, 1, 5]', 'my @a; @a[2]=1; @a[3]=4; my $r = @a.Seq.max({ $_++ }); say $r.raku; say @a.raku';
}

{
    @out = ();
    my @a; @a[2]=1; @a[3]=4; my $r = @a.Seq.minmax({ $_++ }); out $r.raku; out @a.raku;
    is @out.join('~'), '1..5~[Any, Any, 1, 5]', 'my @a; @a[2]=1; @a[3]=4; my $r = @a.Seq.minmax({ $_++ }); say $r.raku; say @a.raku';
}

use Test;

# `for $l` after `$l := …`, and `@a[0] := $ = 4` (#24807).
plan 4;

subtest 'a loop over a variable rebound to a list', {
    plan 7;
    {
        my $l;
        $l := [1, 2];
        my @r;
        @r.push($_) for $l;
        is @r.raku, '[1, 2]', Q⟦my $l; $l := [1, 2]; my @r; @r.push($_) for $l⟧;
    }
    {
        my @a;
        my $m;
        $m := @a;
        @a = 1, 2;
        my @r;
        @r.push($_) for $m;
        is @r.raku, '[1, 2]', Q⟦my @a; my $m; $m := @a; @a = 1, 2; my @r; @r.push($_) for $m⟧;
    }
    {
        my $l;
        $l := {a=>1};
        my @r;
        @r.push(.^name) for $l;
        is @r.raku, '["Pair"]', Q⟦my $l; $l := {a=>1}; my @r; @r.push(.^name) for $l⟧;
    }
    {
        my $l;
        $l := (1, 2, 3).Seq;
        my @r;
        for $l -> $x { @r.push($x) };
        is @r.raku, '[1, 2, 3]', Q⟦my $l; $l := (1, 2, 3).Seq; my @r; for $l -> $x { @r.push($x) }⟧;
    }
    {
        my $l;
        if 1 { $l := [1, 2] };
        my $n = 0;
        $n++ for $l;
        is $n, '2', Q⟦my $l; if 1 { $l := [1, 2] }; my $n = 0; $n++ for $l⟧;
    }
    {
        my $l;
        my $c = { $l := [1, 2] };
        $c();
        my $n = 0;
        $n++ for $l;
        is $n, '2', Q⟦my $l; my $c = { $l := [1, 2] }; $c(); my $n = 0; $n++ for $l⟧;
    }
    {
        my class A { has $.x;
        method m { $!x := [1, 2]; my $n = 0; $n++ for $!x; $n } };
        is A.new.m, '2', Q⟦class A { has $.x; method m { $!x := [1, 2]; my $n = 0; $n++ for $!x; $n } }⟧;
    }
};

subtest 'a variable that keeps its container is one item', {
    plan 2;
    {
        my $l;
        $l := [1, 2];
        my $k = $l;
        my $n = 0;
        $n++ for $k;
        is $n, '1', Q⟦my $l; $l := [1, 2]; my $k = $l; my $n = 0; $n++ for $k⟧;
    }
    {
        my $l;
        my $k = [1, 2];
        $l := $k;
        my $n = 0;
        $n++ for $l;
        is $n, '1', Q⟦my $l; my $k = [1, 2]; $l := $k; my $n = 0; $n++ for $l⟧;
    }
};

subtest 'the loop writes the elements', {
    plan 5;
    {
        my $l;
        $l := [1, 2];
        $_++ for $l;
        is $l.raku, '[2, 3]', Q⟦my $l; $l := [1, 2]; $_++ for $l⟧;
    }
    {
        my $l;
        $l := [1, 2];
        for $l <-> $x { $x++ };
        is $l.raku, '[2, 3]', Q⟦my $l; $l := [1, 2]; for $l <-> $x { $x++ }⟧;
    }
    {
        my @a = 1, 2;
        my $l;
        $l := @a;
        for $l -> \x { x = 8 };
        is @a.raku, '[8, 8]', Q⟦my @a = 1, 2; my $l; $l := @a; for $l -> \x { x = 8 }⟧;
    }
    {
        my @a = 1, 2;
        my $l;
        $l := @a;
        for $l -> $x is rw, $y is rw { $x = 8; $y = 7 };
        is @a.raku, '[8, 7]', Q⟦my @a = 1, 2; my $l; $l := @a; for $l -> $x is rw, $y is rw { $x = 8; $y = 7 }⟧;
    }
    {
        my $l = 3;
        for $l { $_++ };
        $l := [7, $l];
        for $l { $_++ };
        is $l.raku, '[8, 5]', Q⟦my $l = 3; for $l { $_++ }; $l := [7, $l]; for $l { $_++ }⟧;
    }
};

subtest 'an element bound to what an assignment answers', {
    plan 3;
    {
        my @a;
        @a[0] := $ = 4;
        @a[0]++;
        is @a.raku, '[5]', Q⟦my @a; @a[0] := $ = 4; @a[0]++⟧;
    }
    {
        my %h;
        %h<a> := $ = 4;
        %h<a>++;
        is %h.raku, '{:a(5)}', Q⟦my %h; %h<a> := $ = 4; %h<a>++⟧;
    }
    {
        my @a;
        my $z;
        @a[0] := ($z = 4);
        @a[0]++;
        is $z, '5', Q⟦my @a; my $z; @a[0] := ($z = 4); @a[0]++⟧;
    }
};

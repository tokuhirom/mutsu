use Test;

# Assignment targets and operators, compared with rakudo row by row.
plan 8;

subtest 'a block that ends in a declaration answers the variable', {
    plan 8;
    {
        my $r = do { my @z = 7, 8 };
        is $r.raku, '$[7, 8]', Q⟦my $r = do { my @z = 7, 8 }⟧;
    }
    {
        my $r = do { my @z = 7 };
        is $r.raku, '$[7]', Q⟦my $r = do { my @z = 7 }⟧;
    }
    {
        sub f { my @z = 7, 8 };
        my @r := f();
        @r.push(9);
        is @r.raku, '[7, 8, 9]', Q⟦sub f { my @z = 7, 8 }; my @r := f(); @r.push(9)⟧;
    }
    {
        my $r = do { my %z = a => 8 };
        is $r.raku, '${:a(8)}', Q⟦my $r = do { my %z = a => 8 }⟧;
    }
    {
        my $r = do if 1 { my @z = 7, 8 };
        is $r.raku, '$[7, 8]', Q⟦my $r = do if 1 { my @z = 7, 8 }⟧;
    }
    {
        sub f { my Int @z = 7, 8 };
        is f().^name, 'Array[Int]', Q⟦sub f { my Int @z = 7, 8 }⟧;
    }
    {
        my @a = 1,2;
        my $x = 5;
        my $r = do { my $z := @a };
        is "$x $r.raku()", '5 $[1, 2]', Q⟦my @a = 1,2; my $x = 5; my $r = do { my $z := @a }⟧;
    }
    {
        sub f { state @z = 3, 2 };
        f().push(5);
        is f().raku, '[3, 2, 5]', Q⟦sub f { state @z = 3, 2 }; f().push(5)⟧;
    }
};

subtest 'a compound assignment that keeps its target stores nothing', {
    plan 11;
    {
        my $u;
        $u[1] andthen= 6;
        is $u.raku, 'Any', Q⟦my $u; $u[1] andthen= 6⟧;
    }
    {
        my @a;
        @a[2] andthen= 6;
        is @a.raku, '[]', Q⟦my @a; @a[2] andthen= 6⟧;
    }
    {
        my %h;
        %h<x> andthen= 6;
        is %h.raku, '{}', Q⟦my %h; %h<x> andthen= 6⟧;
    }
    {
        my @u;
        @u[1] orelse= 6;
        is @u.raku, '[Any, 6]', Q⟦my @u; @u[1] orelse= 6⟧;
    }
    {
        my @u;
        @u[1] notandthen= 6;
        is @u.raku, '[Any, 6]', Q⟦my @u; @u[1] notandthen= 6⟧;
    }
    {
        my @u = 1,2;
        @u[1] andthen= 6;
        is @u.raku, '[1, 6]', Q⟦my @u = 1,2; @u[1] andthen= 6⟧;
    }
    {
        my $u;
        my $r = ($u andthen= 6);
        is $r.raku, 'Empty', Q⟦my $u; my $r = ($u andthen= 6)⟧;
    }
    {
        my $u = 1;
        my $r = ($u notandthen= 6);
        is $r.raku, 'Empty', Q⟦my $u = 1; my $r = ($u notandthen= 6)⟧;
    }
    {
        my $x := 5;
        $x orelse= 6;
        is $x, '5', Q⟦my $x := 5; $x orelse= 6⟧;
    }
    {
        my class A { has @.l is rw };
        my $o = A.new(l => [1]);
        $o.l &&= 6;
        is $o.raku, 'A.new(l => [6])', Q⟦class A { has @.l is rw }; my $o = A.new(l => [1]); $o.l &&= 6⟧;
    }
    {
        my $r=[1,2,3];
        @$r &&= 7;
        is $r.raku, '$[7]', Q⟦my $r=[1,2,3]; @$r &&= 7⟧;
    }
};

subtest 'a hash is its pairs in a slice assignment', {
    plan 4;
    {
        my @a = 1,2;
        my %h = b => 1;
        @a[0,1] = %h;
        is @a[0].raku, ':b(1)', Q⟦my @a = 1,2; my %h = b => 1; @a[0,1] = %h⟧;
    }
    {
        my @a = 1,2;
        my $h = {b=>1};
        @a[0,1] = $h;
        is @a[0].raku, ':b(1)', Q⟦my @a = 1,2; my $h = {b=>1}; @a[0,1] = $h⟧;
    }
    {
        my @a = 1,2;
        @a[0,1] = bag(5,5);
        is @a[0].^name, 'Pair', Q⟦my @a = 1,2; @a[0,1] = bag(5,5)⟧;
    }
    {
        my %h = a => 1;
        my @a = 1,2;
        @a[0,1] = %h, 3;
        is @a[1].raku, '3', Q⟦my %h = a => 1; my @a = 1,2; @a[0,1] = %h, 3⟧;
    }
};

subtest 'a slice bound to an array shares its elements', {
    plan 3;
    {
        my @a = 1,2;
        my %h;
        %h<a b> := @a;
        %h<a> = 5;
        is @a.raku, '[5, 2]', Q⟦my @a = 1,2; my %h; %h<a b> := @a; %h<a> = 5⟧;
    }
    {
        my @a = 1,2;
        my %h;
        %h<a b> := @a;
        @a[1] = 9;
        is %h<b>, '9', Q⟦my @a = 1,2; my %h; %h<a b> := @a; @a[1] = 9⟧;
    }
    {
        my @a = 1,2;
        my %h;
        %h<x><a b> := @a;
        %h<x><a> = 5;
        is @a.raku, '[5, 2]', Q⟦my @a = 1,2; my %h; %h<x><a b> := @a; %h<x><a> = 5⟧;
    }
};

subtest 'an element bound to a missing nested element', {
    plan 5;
    {
        my %h;
        my @a = 1,2;
        %h<x><a> := @a[0];
        %h<x><a> = 5;
        is @a.raku, '[5, 2]', Q⟦my %h; my @a = 1,2; %h<x><a> := @a[0]; %h<x><a> = 5⟧;
    }
    {
        my %h;
        my @a = 1,2;
        %h<x><y><z> := @a[0];
        %h<x><y><z> = 5;
        is @a.raku, '[5, 2]', Q⟦my %h; my @a = 1,2; %h<x><y><z> := @a[0]; %h<x><y><z> = 5⟧;
    }
    {
        my @h;
        my @a = 1,2;
        @h[1]<k> := @a[0];
        @h[1]<k> = 5;
        is @a.raku, '[5, 2]', Q⟦my @h; my @a = 1,2; @h[1]<k> := @a[0]; @h[1]<k> = 5⟧;
    }
    {
        my %h;
        my %g;
        %h<x><a> := %g<k><l>;
        %h<x><a> = 5;
        is %g.raku, '{:k(${:l(5)})}', Q⟦my %h; my %g; %h<x><a> := %g<k><l>; %h<x><a> = 5⟧;
    }
    {
        my %h;
        my @a = 1,2;
        for ^2 { %h<x>{$_} := @a[$_] };
        $_++ for %h<x>.values;
        is @a.raku, '[2, 3]', Q⟦my %h; my @a = 1,2; for ^2 { %h<x>{$_} := @a[$_] }; $_++ for %h<x>.values⟧;
    }
};

subtest 'a loop over the values of an element', {
    plan 8;
    {
        my %h = x=>{y=>1};
        for %h<x>.values { $_++ };
        is %h.raku, '{:x(${:y(2)})}', Q⟦my %h = x=>{y=>1}; for %h<x>.values { $_++ }⟧;
    }
    {
        my %h = x=>{y=>1};
        for %h<x>.values <-> $v { $v++ };
        is %h.raku, '{:x(${:y(2)})}', Q⟦my %h = x=>{y=>1}; for %h<x>.values <-> $v { $v++ }⟧;
    }
    {
        my @h = {y=>1},;
        $_ = 5 for @h[0].values;
        is @h.raku, '[{:y(5)},]', Q⟦my @h = {y=>1},; $_ = 5 for @h[0].values⟧;
    }
    {
        my %h = x=>{y=>{z=>1}};
        $_++ for %h<x><y>.values;
        is %h.raku, '{:x(${:y(${:z(2)})})}', Q⟦my %h = x=>{y=>{z=>1}}; $_++ for %h<x><y>.values⟧;
    }
    {
        my %h = x=>[1,2];
        my $r = %h<x>;
        $_++ for %h<x>.values;
        is $r.raku, '$[2, 3]', Q⟦my %h = x=>[1,2]; my $r = %h<x>; $_++ for %h<x>.values⟧;
    }
    {
        my class A { has %.h = x=>{y=>1};
        method m { $_++ for %!h<x>.values; %!h } };
        is A.new.m.raku, '{:x(${:y(2)})}', Q⟦class A { has %.h = x=>{y=>1}; method m { $_++ for %!h<x>.values; %!h } }⟧;
    }
    {
        my @a = [1,2],;
        $_++ for @a[*-1].values;
        is @a.raku, '[[2, 3],]', Q⟦my @a = [1,2],; $_++ for @a[*-1].values⟧;
    }
    {
        my %h;
        for %h<x>.values { };
        is %h.raku, '{}', Q⟦my %h; for %h<x>.values { }⟧;
    }
};

subtest 'a hash that is given a range', {
    plan 6;
    {
        my %h = 1..4;
        is %h.sort.raku, '("1" => 2, "3" => 4).Seq', Q⟦my %h = 1..4⟧;
    }
    {
        my class A { has %.h is rw };
        my $o = A.new;
        $o.h = 1..4;
        is $o.h.sort.raku, '("1" => 2, "3" => 4).Seq', Q⟦class A { has %.h is rw }; my $o = A.new; $o.h = 1..4⟧;
    }
    {
        my class A { has %.h };
        is A.new(h => 1..4).h.sort.raku, '("1" => 2, "3" => 4).Seq', Q⟦class A { has %.h }⟧;
    }
    {
        my class A { has %.h = 1..4 };
        is A.new.h.sort.raku, '("1" => 2, "3" => 4).Seq', Q⟦class A { has %.h = 1..4 }⟧;
    }
    {
        my class A { has %.h is rw };
        my $o = A.new;
        try { $o.h = 1..3 };
        is $!.^name, 'X::Hash::Store::OddNumber', Q⟦class A { has %.h is rw }; my $o = A.new; try { $o.h = 1..3 }⟧;
    }
    {
        my class A { has %.h };
        try { A.new(h => 1..3) };
        is $!.^name, 'X::Hash::Store::OddNumber', Q⟦class A { has %.h }; try { A.new(h => 1..3) }⟧;
    }
};

subtest 'a hyper operator keeps the element type', {
    plan 2;
    {
        my Int @t = 1,2;
        is (@t».succ).raku, 'Array[Int].new(2, 3)', Q⟦my Int @t = 1,2⟧;
    }
    {
        my Int @t = 1,2;
        is (@t».Str).raku, '("1", "2")', Q⟦my Int @t = 1,2⟧;
    }
};

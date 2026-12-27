use Test;

# Stores through an object's own AT-KEY/ASSIGN-KEY (#24811).
plan 5;

subtest 'a slice assignment calls ASSIGN-KEY for each key', {
    plan 6;
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) is rw { $!n };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        $h<x y> = 7, 8;
        is (@log, $h.n).raku, '(["x 7", "y 8"], 5)', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) is rw { $!n }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; $h<x y> = 7, 8⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) is rw { $!n };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        $h{"a", "b"} = 1, 2, 3;
        is (@log, $h.n).raku, '(["a 1", "b 2"], 5)', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) is rw { $!n }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; $h{"a", "b"} = 1, 2, 3⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) is rw { $!n };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        my @k = <p q>;
        $h{@k} = 1, 2;
        is (@log, $h.n).raku, '(["p 1", "q 2"], 5)', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) is rw { $!n }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; my @k = <p q>; $h{@k} = 1, 2⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) is rw { $!n };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        $h<x> = 7;
        is (@log, $h.n).raku, '(["x 7"], 5)', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) is rw { $!n }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; $h<x> = 7⟧;
    }
    {
        my class H { has %.s handles <AT-KEY ASSIGN-KEY EXISTS-KEY> };
        my $c = H.new;
        $c<x y> = 7, 8;
        is $c.s.sort.raku, '(:x(7), :y(8)).Seq', Q⟦class H { has %.s handles <AT-KEY ASSIGN-KEY EXISTS-KEY> }; my $c = H.new; $c<x y> = 7, 8⟧;
    }
    {
        my class H { has %.s handles <AT-KEY ASSIGN-KEY EXISTS-KEY> };
        my $c = H.new;
        $c<x>++;
        $c<x> += 4;
        is $c.s.sort.raku, '(:x(5),).Seq', Q⟦class H { has %.s handles <AT-KEY ASSIGN-KEY EXISTS-KEY> }; my $c = H.new; $c<x>++; $c<x> += 4⟧;
    }
};

subtest 'a modification writes into what AT-KEY answers', {
    plan 6;
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) is rw { $!n };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        $h<x>++;
        is (@log, $h.n).raku, '([], 6)', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) is rw { $!n }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; $h<x>++⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) is rw { $!n };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        --$h<x>;
        is (@log, $h.n).raku, '([], 4)', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) is rw { $!n }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; --$h<x>⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) is rw { $!n };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        $h<x> += 2;
        is (@log, $h.n).raku, '([], 7)', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) is rw { $!n }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; $h<x> += 2⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) is rw { $!n };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        $h<x> .= succ;
        is (@log, $h.n).raku, '([], 6)', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) is rw { $!n }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; $h<x> .= succ⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) is rw { $!n };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        $h<x> min= 1;
        is (@log, $h.n).raku, '([], 1)', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) is rw { $!n }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; $h<x> min= 1⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) is rw { $!n };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        ($h<x>, my $y) = 3, 4;
        is (@log, $h.n).raku, '([], 3)', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) is rw { $!n }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; ($h<x>, my $y) = 3, 4⟧;
    }
};

subtest 'a bare value refuses it', {
    plan 4;
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) { 5 };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        my $r = do { try { $h<x>++ }; $! ?? "died" !! "lived" };
        is (@log, $r).raku, '([], "died")', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) { 5 }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; my $r = do { try { $h<x>++ }; $! ?? "died" !! "lived" }⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) { 5 };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        my $r = do { try { $h<x> += 2 }; $! ?? "died" !! "lived" };
        is (@log, $r).raku, '([], "died")', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) { 5 }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; my $r = do { try { $h<x> += 2 }; $! ?? "died" !! "lived" }⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) { 5 };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        my $r = do { try { $h<x> .= succ }; $! ?? "died" !! "lived" };
        is (@log, $r).raku, '([], "died")', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) { 5 }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; my $r = do { try { $h<x> .= succ }; $! ?? "died" !! "lived" }⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) { 5 };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        my $r = do { try { ($h<x>, my $y) = 3, 4 }; $! ?? "died" !! "lived" };
        is (@log, $r).raku, '([], "died")', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) { 5 }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; my $r = do { try { ($h<x>, my $y) = 3, 4 }; $! ?? "died" !! "lived" }⟧;
    }
};

subtest 'an object in an element or an attribute', {
    plan 6;
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) is rw { $!n };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        my @c = $h,;
        @c[0]<x> += 2;
        is (@log, $h.n).raku, '([], 7)', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) is rw { $!n }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; my @c = $h,; @c[0]<x> += 2⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) is rw { $!n };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        my @c = $h,;
        @c[0]<x>++;
        is (@log, $h.n).raku, '([], 6)', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) is rw { $!n }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; my @c = $h,; @c[0]<x>++⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) is rw { $!n };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        my %c = a => $h;
        %c<a><x> .= succ;
        is (@log, $h.n).raku, '([], 6)', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) is rw { $!n }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; my %c = a => $h; %c<a><x> .= succ⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) is rw { $!n };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        my %c = a => $h;
        %c<a><x y> = 7, 8;
        is (@log, $h.n).raku, '(["x 7", "y 8"], 5)', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) is rw { $!n }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; my %c = a => $h; %c<a><x y> = 7, 8⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) is rw { $!n };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        my class O { has $.c;
        method m { $!c<x> += 2 } };
        O.new(c => $h).m;
        is (@log, $h.n).raku, '([], 7)', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) is rw { $!n }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; my class O { has $.c; method m { $!c<x> += 2 } }; O.new(c => $h).m⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-KEY($k) is rw { $!n };
        method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } };
        my $h = H.new;
        my sub c { $h };
        (c()<x>, my $y) = 3, 4;
        is (@log, $h.n).raku, '([], 3)', Q⟦my @log; my class H { has $.n = 5; method AT-KEY($k) is rw { $!n }; method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; $v } }; my $h = H.new; my sub c { $h }; (c()<x>, my $y) = 3, 4⟧;
    }
};

subtest 'positions', {
    plan 6;
    {
        my @log;
        my class H { has $.n = 5;
        method AT-POS($k) is rw { $!n };
        method ASSIGN-POS($k, $v) { @log.push: "$k $v"; $v };
        method elems { 3 } };
        my $h = H.new;
        $h[0] = 7;
        is (@log, $h.n).raku, '(["0 7"], 5)', Q⟦my @log; my class H { has $.n = 5; method AT-POS($k) is rw { $!n }; method ASSIGN-POS($k, $v) { @log.push: "$k $v"; $v }; method elems { 3 } }; my $h = H.new; $h[0] = 7⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-POS($k) is rw { $!n };
        method ASSIGN-POS($k, $v) { @log.push: "$k $v"; $v };
        method elems { 3 } };
        my $h = H.new;
        $h[0, 1] = 3, 4;
        is (@log, $h.n).raku, '([], 4)', Q⟦my @log; my class H { has $.n = 5; method AT-POS($k) is rw { $!n }; method ASSIGN-POS($k, $v) { @log.push: "$k $v"; $v }; method elems { 3 } }; my $h = H.new; $h[0, 1] = 3, 4⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-POS($k) is rw { $!n };
        method ASSIGN-POS($k, $v) { @log.push: "$k $v"; $v };
        method elems { 3 } };
        my $h = H.new;
        $h[0]++;
        is (@log, $h.n).raku, '([], 6)', Q⟦my @log; my class H { has $.n = 5; method AT-POS($k) is rw { $!n }; method ASSIGN-POS($k, $v) { @log.push: "$k $v"; $v }; method elems { 3 } }; my $h = H.new; $h[0]++⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-POS($k) is rw { $!n };
        method ASSIGN-POS($k, $v) { @log.push: "$k $v"; $v };
        method elems { 3 } };
        my $h = H.new;
        $h[1] += 2;
        is (@log, $h.n).raku, '([], 7)', Q⟦my @log; my class H { has $.n = 5; method AT-POS($k) is rw { $!n }; method ASSIGN-POS($k, $v) { @log.push: "$k $v"; $v }; method elems { 3 } }; my $h = H.new; $h[1] += 2⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-POS($k) is rw { $!n };
        method ASSIGN-POS($k, $v) { @log.push: "$k $v"; $v };
        method elems { 3 } };
        my $h = H.new;
        my @c = $h,;
        @c[0][0, 1] = 7, 8;
        is (@log, $h.n).raku, '([], 8)', Q⟦my @log; my class H { has $.n = 5; method AT-POS($k) is rw { $!n }; method ASSIGN-POS($k, $v) { @log.push: "$k $v"; $v }; method elems { 3 } }; my $h = H.new; my @c = $h,; @c[0][0, 1] = 7, 8⟧;
    }
    {
        my @log;
        my class H { has $.n = 5;
        method AT-POS($k) is rw { $!n };
        method ASSIGN-POS($k, $v) { @log.push: "$k $v"; $v };
        method elems { 3 } };
        my $h = H.new;
        my @c = $h,;
        @c[0][1] .= succ;
        is (@log, $h.n).raku, '([], 6)', Q⟦my @log; my class H { has $.n = 5; method AT-POS($k) is rw { $!n }; method ASSIGN-POS($k, $v) { @log.push: "$k $v"; $v }; method elems { 3 } }; my $h = H.new; my @c = $h,; @c[0][1] .= succ⟧;
    }
};

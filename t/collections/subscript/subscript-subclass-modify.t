use Test;

# Modifying an element of a Hash subclass with its own AT-KEY/ASSIGN-KEY (#24823).
plan 2;

subtest 'a Hash subclass: only a plain assignment calls ASSIGN-KEY', {
    plan 9;
    {
        my @log;
        my class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } };
        my $h = H.new;
        $h<x> = 7;
        is (@log, $h.sort.List).raku, '(["x 7"], (:x(7),))', Q⟦my @log; class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } }; my $h = H.new; $h<x> = 7⟧;
    }
    {
        my @log;
        my class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } };
        my $h = H.new;
        $h<x y> = 7, 8;
        is (@log, $h.sort.List).raku, '(["x 7", "y 8"], (:x(7), :y(8)))', Q⟦my @log; class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } }; my $h = H.new; $h<x y> = 7, 8⟧;
    }
    {
        my @log;
        my class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } };
        my $h = H.new;
        $h<x>++;
        is (@log, $h.sort.List).raku, '([], (:x(1),))', Q⟦my @log; class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } }; my $h = H.new; $h<x>++⟧;
    }
    {
        my @log;
        my class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } };
        my $h = H.new;
        $h<x> += 2;
        is (@log, $h.sort.List).raku, '([], (:x(2),))', Q⟦my @log; class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } }; my $h = H.new; $h<x> += 2⟧;
    }
    {
        my @log;
        my class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } };
        my $h = H.new;
        $h<x> //= 3;
        is (@log, $h.sort.List).raku, '([], (:x(3),))', Q⟦my @log; class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } }; my $h = H.new; $h<x> //= 3⟧;
    }
    {
        my @log;
        my class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } };
        my $h = H.new;
        ($h<x>, my $y) = 3, 4;
        is (@log, $h.sort.List).raku, '([], (:x(3),))', Q⟦my @log; class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } }; my $h = H.new; ($h<x>, my $y) = 3, 4⟧;
    }
    {
        my @log;
        my class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } };
        my $h = H.new;
        $h<x y> »+=» 1;
        is (@log, $h.sort.List).raku, '([], (:x(1), :y(1)))', Q⟦my @log; class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } }; my $h = H.new; $h<x y> »+=» 1⟧;
    }
    {
        my @log;
        my class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } };
        my $h = H.new;
        my @c = $h,;
        @c[0]<x> += 2;
        is (@log, $h.sort.List).raku, '([], (:x(2),))', Q⟦my @log; class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } }; my $h = H.new; my @c = $h,; @c[0]<x> += 2⟧;
    }
    {
        my @log;
        my class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } };
        my $h = H.new;
        my %c = a => $h;
        %c<a><x>++;
        is (@log, $h.sort.List).raku, '([], (:x(1),))', Q⟦my @log; class H is Hash { method ASSIGN-KEY($k, $v) { @log.push: "$k $v"; callsame } }; my $h = H.new; my %c = a => $h; %c<a><x>++⟧;
    }
};

subtest 'an AT-KEY that is not rw answers a value', {
    plan 8;
    {
        my class H is Hash { method AT-KEY($k) { callsame };
        method ASSIGN-KEY($k, $v) { callsame } };
        my $h = H.new;
        my $r = do { try { $h<x>++ }; $! ?? "died" !! "lived" };
        is ($r, $h.sort.List).raku, '("died", ())', Q⟦class H is Hash { method AT-KEY($k) { callsame }; method ASSIGN-KEY($k, $v) { callsame } }; my $h = H.new; my $r = do { try { $h<x>++ }; $! ?? "died" !! "lived" }⟧;
    }
    {
        my class H is Hash { method AT-KEY($k) { callsame };
        method ASSIGN-KEY($k, $v) { callsame } };
        my $h = H.new;
        my $r = do { try { $h<x> += 2 }; $! ?? "died" !! "lived" };
        is ($r, $h.sort.List).raku, '("died", ())', Q⟦class H is Hash { method AT-KEY($k) { callsame }; method ASSIGN-KEY($k, $v) { callsame } }; my $h = H.new; my $r = do { try { $h<x> += 2 }; $! ?? "died" !! "lived" }⟧;
    }
    {
        my class H is Hash { method AT-KEY($k) { callsame };
        method ASSIGN-KEY($k, $v) { callsame } };
        my $h = H.new;
        my $r = do { try { $h<x> //= 3 }; $! ?? "died" !! "lived" };
        is ($r, $h.sort.List).raku, '("died", ())', Q⟦class H is Hash { method AT-KEY($k) { callsame }; method ASSIGN-KEY($k, $v) { callsame } }; my $h = H.new; my $r = do { try { $h<x> //= 3 }; $! ?? "died" !! "lived" }⟧;
    }
    {
        my class H is Hash { method AT-KEY($k) { callsame };
        method ASSIGN-KEY($k, $v) { callsame } };
        my $h = H.new;
        my $r = do { try { ($h<x>, my $y) = 3, 4 }; $! ?? "died" !! "lived" };
        is ($r, $h.sort.List).raku, '("died", ())', Q⟦class H is Hash { method AT-KEY($k) { callsame }; method ASSIGN-KEY($k, $v) { callsame } }; my $h = H.new; my $r = do { try { ($h<x>, my $y) = 3, 4 }; $! ?? "died" !! "lived" }⟧;
    }
    {
        my class H is Hash { method AT-KEY($k) { callsame };
        method ASSIGN-KEY($k, $v) { callsame } };
        my $h = H.new;
        my $r = do { try { my @c = $h,; @c[0]<x>++ }; $! ?? "died" !! "lived" };
        is ($r, $h.sort.List).raku, '("died", ())', Q⟦class H is Hash { method AT-KEY($k) { callsame }; method ASSIGN-KEY($k, $v) { callsame } }; my $h = H.new; my $r = do { try { my @c = $h,; @c[0]<x>++ }; $! ?? "died" !! "lived" }⟧;
    }
    {
        my class H is Hash { method AT-KEY($k) { callsame };
        method ASSIGN-KEY($k, $v) { callsame } };
        my $h = H.new;
        my $r = do { try { $h<x> = 1; $h<x> += 2 }; $! ?? "died" !! "lived" };
        is ($r, $h.sort.List).raku, '("died", (:x(1),))', Q⟦class H is Hash { method AT-KEY($k) { callsame }; method ASSIGN-KEY($k, $v) { callsame } }; my $h = H.new; my $r = do { try { $h<x> = 1; $h<x> += 2 }; $! ?? "died" !! "lived" }⟧;
    }
    {
        my class H is Hash { method b($k) { self.AT-KEY($k) };
        method c($k) { self.Hash::AT-KEY($k) } };
        my $h = H.new;
        my $r := $h.b("x");
        my $s := $h.c("x");
        is ($r.VAR.^name, $s.VAR.^name).raku, '("Any", "Any")', Q⟦class H is Hash { method b($k) { self.AT-KEY($k) }; method c($k) { self.Hash::AT-KEY($k) } }; my $h = H.new; my $r := $h.b("x"); my $s := $h.c("x")⟧;
    }
    {
        my class H is Hash { method AT-KEY($k) is raw { callsame } };
        my $h = H.new;
        $h<x>++;
        $h<x> += 3;
        is $h.sort.List.raku, '(:x(4),)', Q⟦class H is Hash { method AT-KEY($k) is raw { callsame } }; my $h = H.new; $h<x>++; $h<x> += 3⟧;
    }
};

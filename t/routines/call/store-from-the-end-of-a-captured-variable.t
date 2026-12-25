use Test;

# `$i[1][*-1] = v` counts from the end of the inner array also when a closure
# captured `$i`.
plan 8;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @o; my $i = [1, [2, 3]]; my &f = { $i }; $i[1][*-1] = 5; @o.push(($i.gist).gist); @o.join("|") })).raku,
    Q｢"[1 [2 5]]"｣;
is (e({ my @o; my $i = [1, [2, 3]]; my &f = { $i }; $i[*-1][*-1] = 5; @o.push(($i.gist).gist); @o.join("|") })).raku,
    Q｢"[1 [2 5]]"｣;
is (e({ my @o; my $h = {a => [2, 3]}; my &f = { $h }; $h<a>[*-1] = 5; @o.push(($h.gist).gist); @o.join("|") })).raku,
    Q｢"\{a => [2 5]}"｣;
is (e({ my @o; my @a = 1, [2, 3]; my &f = { @a }; @a[1][*-1] = 5; @o.push((@a.gist).gist); @o.join("|") })).raku,
    Q｢"[1 [2 5]]"｣;
is (e({ my @o; my $i = [1, [2, [3, 4]]]; my &f = { $i }; $i[1][1][*-1] = 5; @o.push(($i.gist).gist); @o.join("|") })).raku,
    Q｢"[1 [2 [3 5]]]"｣;
is (e({ my @o; my $i = [1, [2, 3]]; my &f = { $i }; $i[1][*-1] += 5; $i[1][*-2]++; @o.push(($i.gist).gist); @o.join("|") })).raku,
    Q｢"[1 [3 8]]"｣;
is (e({ my @o; my $i = [1, [2, 3]]; my &f = { $i }; $i[1][*-1] := my $z; $z = 8; @o.push(($i.gist).gist); @o.join("|") })).raku,
    Q｢"X::Bind::Slice"｣;
is (e({ my @o; my $i = [1, [2, 3]]; my &f = { $i }; $i[*-1]<a> = 8 if 0; $i[*-2] = 7; @o.push(($i.gist).gist); @o.join("|") })).raku,
    Q｢"[7 [2 3]]"｣;

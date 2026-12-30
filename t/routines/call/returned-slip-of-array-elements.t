use Test;

# `|@a` and `slip @a` as the value of a routine hold the element containers.

# Run CODE, and compare what it says and what it dies with.
sub row(Str $code, Str $said, Str $died) {
    my @lines;
    my $error = '';
    {
        my $*OUT = class { method print(*@s) { @lines.push(@s.join); True }; method flush { } }.new;
        EVAL $code;
        CATCH { default { $error = .message.lines[0] // '' } }
    }
    is-deeply (@lines.join.chomp, $error), ($said, $died), $code;
}

plan 33;

row 'my @a = 1, 2; sub f { |@a }; f().map({ $_ = 5 }).eager; say @a', '[5 5]', '';
row 'my @a = 1, 2; sub f { slip @a }; f().map({ $_ = 5 }).eager; say @a', '[5 5]', '';
row 'my @a = 1, 2; sub f { return slip @a }; f().map({ $_ = 5 }).eager; say @a', '[5 5]', '';
row 'my @a = 1, 2; sub f { return slip(|@a) }; $_ = 5 for f(); say @a', '[5 5]', '';
row 'my @a = 1, 2; sub f { |@a }; $_ = 5 for f(); say @a', '[5 5]', '';
row 'my @a = 1, 2; sub f { return |@a }; $_ = 5 for f(); say @a', '[5 5]', '';
row 'my @a = 1, 2; sub f { |@a }; my @b = f(); @b[0] = 9; say @a, @b', '[1 2][9 2]', '';
row 'my @a = 1, 2; sub f { |@a }; my @b = f(), 3; @b[0] = 9; say @a, @b', '[1 2][9 2 3]', '';
row 'my @a = 1, 2; sub f { |@a }; my $b = f(); @a[0] = 9; say $b.raku', '$(slip(9, 2))', '';
row 'my @a = 1, 2; sub f { |@a }; my ($x, $y) = f(); $x = 9; say @a, $x', '[1 2]9', '';
row 'my @a = 1, 2; sub f { |@a }; my @b := (f(), 3); @b[0] = 9; say @a', '[9 2]', '';
row 'my @a = 1, 2; sub f { |@a }; f()[0] = 9; say @a', '[9 2]', '';
row 'my @a = 1, 2; sub f { |@a }; f()[0]++; say @a', '[2 2]', '';
row 'my @a = 1, 2; sub f { |@a }; sub g(*@x) { @x[0] = 9 }; g(f()); say @a', '[1 2]', '';
row 'my @a = 1, 2; sub f { |@a }; sub g($x is rw, $y) { $x = 9 }; g(|f()); say @a', '[9 2]', '';
row 'my @a = 1, 2; sub f { |@a }; my %h = f(); say %h', '{1 => 2}', '';
row 'my @a = 1, 2; sub f { |@a }; say [+] f(); say f().raku; say f().elems; say (0, f(), 3).raku', '3
slip(1, 2)
2
(0, 1, 2, 3)', '';
row 'my @a = 1, 2; class C { has @.b = 3, 4; method m { |@!b }; method n { slip @!b }; method o { |@.b } }; my $c = C.new; $_ = 0 for $c.m; say $c.b; $_ = 1 for $c.n; say $c.b; $_ = 2 for $c.o; say $c.b', '[0 0]
[1 1]
[2 2]', '';
row 'my @a = lazy 1..4; sub f { |@a }; for f() { $_ = 9 }; say @a[^4]', '(9 9 9 9)', '';
row 'my @a = [1,2],[3]; sub f { |@a }; say f().map({ .elems }); f()[0][0] = 7; say @a', '(2 1)
[[7 2] [3]]', '';
row 'my int @a = 1, 2; sub f { |@a }; say f(); say @a', '(1 2)
[1 2]', '';
row 'my @a[2] = 1, 2; sub f { |@a }; say f()', '(1 2)', '';
row 'my @a[2;2] = (1, 2),(3,4); sub f { |@a }; say f()', '(1 2 3 4)', '';
row 'my @a = 1, Nil, 3; sub f { |@a }; say f().raku', 'slip(1, Any, 3)', '';
row 'my @a = 1, 2; sub f { |@a }; my $s := f(); $s[0] = 7; say @a', '[7 2]', '';
row 'my @a = 1, 2; sub f { |@a.reverse }; $_ = 5 for f(); say @a', '[5 5]', '';
row 'my @a = 1, 2; sub f { |@a[0,1] }; $_ = 5 for f(); say @a', '[5 5]', '';
row 'my %h = a => 1; sub f { |%h }; .value = 5 for f(); say %h', '{a => 5}', '';
row 'my @a = 1, 2; sub f { |@a, 3 }; f().map({ $_ = 5 if $_ < 3 }).eager; say @a', '[5 5]', '';
row 'my @a = 1, 2; sub f { (|@a) }; $_ = 5 for f(); say @a', '[5 5]', '';
row 'my @a = 1, 2; sub f { if 1 { |@a } }; $_ = 5 for f(); say @a', '[5 5]', '';
row 'my @a = 1, 2; sub f { |@a }; push my @c, f(); @c[0] = 9; say @a, @c; my @d; @d.append(f()); @d[0] = 8; say @a, @d', '[1 2][9 2]
[1 2][8 2]', '';
row 'my @a = 1, 2; sub f { |@a }; my $x = f().first; $x = 5; say @a; my @s = f().sort; @s[0] = 6; say @a', '[1 2]
[1 2]', '';

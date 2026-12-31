use Test;

plan 52;

# The block of a loop whose parameter a signature binds is made once: its
# `state` variables and its `once` last as long as the loop.
sub counted(&run) {
    my @seen;
    run(@seen);
    @seen.join(' ');
}

is counted(-> @s { my $i = 0; while $i++ < 3 -> Bool $x { state $n = 0; @s.push: ++$n } }), '1 2 3',
    'state in `while -> Type $x`';
is counted(-> @s { my $i = 0; while $i++ < 3 -> $x where True { state $n = 0; @s.push: ++$n } }), '1 2 3',
    'state in `while -> $x where`';
is counted(-> @s { my $i = 0; while $i++ < 3 -> Bool() $x { once @s.push: 'once'; @s.push: $i } }), 'once 1 2 3',
    'once in `while -> Type() $x`';
is counted(-> @s { my $i = 0; while $i++ < 3 -> $_ { state $n = 0; @s.push: ++$n } }), '1 2 3',
    'state in `while -> $_`';
is counted(-> @s { my $i = 0; while $i++ < 3 -> $_ is copy { state $n = 0; @s.push: ++$n } }), '1 2 3',
    'state in `while -> $_ is copy`';
is counted(-> @s { my $i = 0; while $i++ < 3 -> $x, $y? { state $n = 0; @s.push: ++$n } }), '1 2 3',
    'state in `while -> $x, $y?`';
is counted(-> @s { my $i = 0; while $i++ < 3 -> *@x { state $n = 0; @s.push: ++$n } }), '1 2 3',
    'state in `while -> *@x`';
is counted(-> @s { my $i = 0; until $i++ > 2 -> :$x { state $n = 0; @s.push: ++$n } }), '1 2 3',
    'state in `until -> :$x`';
is counted(-> @s { my $i = 0; repeat -> $_ { state $n = 0; @s.push: ++$n } while $i++ < 2 }), '1 2 3',
    'state in `repeat -> $_`';
is counted(-> @s { my $i = 0; repeat -> *@x { state $n = 0; @s.push: ++$n } until $i++ > 1 }), '1 2 3',
    'state in `repeat -> *@x`';

sub again { counted(-> @s { my $i = 0; while $i++ < 2 -> Bool $x { state $n = 0; @s.push: ++$n } }) }
is (again(), again()), ('1 2', '1 2'), 'a loop that runs again starts over';

{
    my @k;
    my $i = 0;
    while $i++ < 3 && $i -> Int $x { @k.push: { $x } }
    is @k».(), (1, 2, 3), 'each pass has a parameter of its own';
    my @m;
    while (my $j = $i++) < 7 -> Bool $x { @m.push: $j }
    is @m, [4, 5, 6], 'the block sees what the condition declares';
}

# A loop as an expression.
{
    my $i = 0;
    is (do while $i++ < 3 && 3 -> Int $x { $x + $i }), (4, 5, 6), 'the values of `do while -> Int $x`';
    $i = 0;
    is (do repeat -> $_ { 7 } while $i++ < 3), (7, 7, 7, 7), 'the values of `do repeat -> $_`';
    $i = 0;
    my @r = do until $i++ > 2 -> Bool $x { $i };
    is @r, [1, 2, 3], 'the value a variable has in its turn';
    $i = 0;
    my &f = { $i };
    @r = do while $i++ < 3 { f() };
    is @r, [1, 2, 3], 'so with a call that answers the variable';
}

# Binding another variable does not take the block's `$_`.
{
    $_ = 40;
    until !5 -> $x is raw { $_ = 12; last }
    is $_, 12, 'a store to `$_` in `until -> $x is raw`';
    { my $y; $y := (5 + 0).abs; $_ = 13 }
    is $_, 13, 'a store to `$_` beside a `:=` of another variable';
    { my $y; $y := 5; $_ := 14; is $_, 14, '`$_` bound again' }
}

# A `$_` bound to a value refuses a store.
my $refused = 'Cannot assign to an immutable value';
throws-like { with (1, 2).Seq -> $_ is raw { $_ = 7 } }, X::AdHoc, message => $refused, 'a Seq';
throws-like { given 1..3 -> $_ is raw { $_ = 7 } }, X::AdHoc, message => $refused, 'a Range';
throws-like { given 1 { $_ := (1, 2); $_ = 8 } }, X::AdHoc, message => $refused, '`$_ :=` a List';
throws-like { my $r := 1..3; given $r -> $x is raw { $x = 8 } }, X::AdHoc, message => $refused,
    'a variable bound to a Range';
{
    my @a = 1, 2;
    throws-like { given 1 { $_ := @a; $_ = 8 } }, X::AdHoc, message => $refused, '`$_ :=` an Array';
    is @a, [1, 2], 'which keeps its elements';
    given 1 { $_ := @a; .push: 3 }
    is @a, [1, 2, 3], 'and takes a push';
    my $v = 1..3;
    given $v -> $_ is raw { $_ = 8 }
    is $v, 8, 'a variable that holds a Range takes the store';
}

# An untyped `is copy` parameter of a block is a Mu.
{
    my $seen;
    given any(3, 4) -> $x is copy where 3 { $x = $x + 1; $seen = $x.raku }
    is $seen, 'any(4, 5)', 'a Junction through `given -> $x is copy where`';
    is (-> $x is copy { $x = Mu; $x.raku })(3), 'Mu', 'a block takes Mu';
    is (-> $x is copy { $x = Nil; $x.raku })(3), 'Mu', 'and is reset to it';
    is (-> $x is copy { $x.VAR.of.raku })(3), 'Mu', 'its type';
    throws-like { (sub ($x is copy) { $x = Mu })(3) }, X::TypeCheck::Assignment, 'a routine does not';
}

# The container behind a condition.
{
    my %h = k => 1;
    my @a = 1, 2;
    my $i = 0;
    while $i++ < 1 && %h<k> -> $x is raw { $x = 9 }
    is %h<k>, 9, '`COND && %h<k> -> $x is raw`';
    $i = 0;
    while $i++ < 1 && @a[0] -> $x is rw { $x = 9 }
    is @a, [9, 2], '`COND && @a[0] -> $x is rw`';
    $i = 0;
    while $i++ < 1 && @a[1] -> $_ is raw { $_ = 8 }
    is @a, [9, 8], '`COND && @a[1] -> $_ is raw`';
    my $y;
    (($y := 1 && %h<k>)) = 7;
    is %h<k>, 7, 'a bind as an expression';
    my $z := %h<none>;
    is %h.elems, 1, 'no element is made';
}

# What the condition declares is one variable of the scope around the loop.
{
    my $i = 0;
    while (my $j = $i++) < 3 -> Bool $x { }
    is $j, 3, 'a variable declared in the condition is there after the loop';
    my @seen;
    $i = 0;
    while (my Int $k = $i++) < 3 { @seen.push: { $k } }
    is @seen».(), (3, 3, 3), 'and a closure of the body holds that one';
    $i = 0;
    is (do while (my $m = $i++) < 3 -> Bool $x { $m }), (0, 1, 2), 'and the loop has values';
    my @pairs;
    $i = 0;
    while (my ($a, $b) = $i++, 5)[0] < 3 -> Bool $x { @pairs.push: "$a$b" }
    is @pairs, <05 15 25>, 'a list of variables';
}

# A `$_` bound in a `given` ends with it.
{
    my @a = 1, 2;
    my $v = 1;
    sub after(&c) { c(); $_ = 5; $_ }
    is after({ given 1 { $_ := @a; 3 } }), 5, 'the caller stores into its own `$_`';
    is @a, [1, 2], 'not into the Array';
    given 1 { given 2 { $_ := $v } }
    $_ = 7;
    is $v, 1, 'nor does the block around it';
    throws-like { given 1 { given 2 { $_ := $v }; $_ = 5 } }, X::AdHoc, message => $refused,
        'whose `$_` is as read-only as before';
}

# A body that only reads its `$_`.
{
    $_ = 'outer';
    my $i = 0;
    my @seen;
    while $i++ < 3 && $_ ~ $i -> $_ { next if .ends-with('2'); @seen.push($_) }
    is-deeply @seen, ['outer1', 'outer3'], 'the condition reads the enclosing topic';
    is $_, 'outer', 'which is there after the loop';
    my @q = 0, '', 7;
    my @falsy;
    until @q.shift -> $_ { @falsy.push($_) }
    is-deeply @falsy, [0, ''], 'until hands over the false values';
    $i = 0;
    is-deeply (do while $i++ < 3 && $i -> $_ { $_ * 2 }).List, (2, 4, 6), 'the values of the loop';
    sub store($x is rw) { $x = 5 }
    $i = 0;
    dies-ok { while $i++ < 1 && $i -> $_ { store($_) } }, 'the topic is read-only';
    my @warned;
    {
        CONTROL { when CX::Warn { @warned.push(.message.lines[0]); .resume } }
        my @u = Any, 1;
        my @r = do until @u.shift -> $_ { my $s = .Str; $s };
    }
    is-deeply @warned, ['Use of uninitialized value of type Any in string context.'],
        'a warning names no hidden variable';
}

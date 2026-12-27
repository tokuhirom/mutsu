use Test;

# The container of an `is copy` parameter takes the parameter's type, in a loop
# as in a routine, and `:=` checks what it binds to a typed parameter.

sub message(&code) { try { code(); return 'lived' }; $!.message.lines.head }

is message({ for 1 -> Int $x is copy { $x = "a" } }),
    'Type check failed in assignment to $x; expected Int but got Str ("a")', 'one parameter';
is message({ for 1, 2 -> Int $x is copy, $y { $x = "a" } }),
    'Type check failed in assignment to $x; expected Int but got Str ("a")', 'two parameters';
is message({ for 1 -> Int $x is copy { $x += 0.5 } }),
    'Type check failed in assignment to $x; expected Int but got Rat (1.5)', 'a compound assignment';
is message({ for 1 -> Int $x is copy { my $c = { $x = "a" }; $c() } }),
    'Type check failed in assignment to $x; expected Int but got Str ("a")', 'in a closure';

is do { my @r; for "1", "2" -> Int() $x is copy { $x = "5"; @r.push: $x.raku }; @r.join(' ') },
    '5 5', 'a coercion type coerces what is assigned';
is do { my @r; for 1, 2, 3 -> Int $x is copy, Int $y? is copy { $x++; $y = 3; @r.push: $x + $y }; @r.join(' ') },
    '5 7', 'values of the type are taken';

# The nominal type counts, as in a routine.
is do { my $r; for 3 -> UInt $x is copy { $x = -1; $r = $x }; $r }, -1, 'a subset is asked of the item only';
is do { my $r; for 3 -> Int:D $x is copy { $x = Int; $r = $x }; $r.raku }, 'Int', 'so is a :D';

# A typed variable outside the loop is another variable.
{
    my Int $x = 3;
    my @r;
    for "a" -> $x is copy { $x = "b"; @r.push: $x }
    for "a" -> Str $x is copy { $x = "c"; @r.push: $x }
    for "a", 1 -> $x is copy, $y { $x = "d"; @r.push: $x }
    is @r.join, 'bcd', 'the parameter does not have the type of the outer variable';
    try { for "a" -> Str $x is copy { die } }
    $x = 4;
    is $x, 4, 'the outer variable keeps its value';
    is message({ $x = "c" }),
        'Type check failed in assignment to $x; expected Int but got Str ("c")', 'and its type';
}
{
    my $x = 3;
    for 1 -> Int $x is copy { $x = 2 }
    for 1, 2 -> Int $x is copy, $y { $x = 2 }
    $x = "s";
    is $x, 's', 'nor does the outer variable get the type of the parameter';
}

# Binding.
is message({ for 1 -> Int $x is copy { $x := "a" } }),
    'Type check failed in binding; expected Int but got Str ("a")', ':= in a loop';
is message({ my $v = 1; for $v -> Int $x is rw { $x := "a" } }),
    'Type check failed in binding; expected Int but got Str ("a")', ':= to an is rw parameter of a loop';
is message({ sub l(Int $x is rw) { $x := "a" }; my $z = 3; l($z) }),
    'Type check failed in binding; expected Int but got Str ("a")', ':= to an is rw parameter of a routine';
is message({ sub i(Int:D $x is copy) { $x := Int }; i(3) }),
    'Type check failed in binding; expected Int:D but got Int (Int)', ':= asks the whole type';
is do { sub f(Int $x is copy) { { my $x = "a"; $x := "b"; $x } }; f(2) }, 'b',
    'a variable of the body with the same name is not checked';
is do { my $r; for 1 -> Int $x is copy { my $y = 5; $x := $y; $y = 6; $r = $x }; $r }, 6,
    'a value of the type is bound';

done-testing;

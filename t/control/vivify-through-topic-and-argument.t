use Test;

# A write through `$_`, an argument or a method receiver obeys the declared
# type of the variable behind it, and vivifies its elements (#23276).

sub refuses(&code, Str $expected, Str $what) {
    my $message = '';
    { code(); CATCH { default { $message = .message } } }
    is $message, $expected, $what;
}

{
    my Int $s = 3;
    refuses { given $s { $_ = 'x' } },
        'Type check failed in assignment to $s; expected Int but got Str ("x")',
        'given: an assignment to $_';
    refuses { with $s { $_ = 'x' } },
        'Type check failed in assignment to $s; expected Int but got Str ("x")',
        'with';
    refuses { $_ = 'x' given $s },
        'Type check failed in assignment to $s; expected Int but got Str ("x")',
        'the statement modifier';
    refuses { given $s { $_ ~= 'x' } },
        'Type check failed in assignment to $s; expected Int but got Str ("3x")',
        'an assignment operator';
    is $s, 3, 'the variable keeps its value';
    given $s { $_ = 4 }
    is $s, 4, 'a value of the type is assigned';
}

{
    my Int @a = 3;
    dies-ok { given @a[0] { $_ = 'x' } }, 'given on an element of a typed array';
    is-deeply @a[0], 3, 'which keeps its value';
    my Int %h = a => 3;
    dies-ok { with %h<a> { $_ = 'x' } }, 'with on an element of a typed hash';
    is-deeply %h<a>, 3, 'which keeps its value';
    given @a[0] { $_ = 5 }
    is-deeply @a[0], 5, 'a value of the type is assigned to the element';
}

{
    my Int $s;
    refuses { given $s { $_[0] = 1 } },
        'Type check failed in assignment to $s; expected Int but got Array ([])',
        'an element of $_ in given';
    refuses { for $s { $_[0] = 1 } },
        'Type check failed in assignment to $s; expected Int but got Array ([])',
        'and in for';
    refuses { $s[0].push(1) },
        'Type check failed in assignment to $s; expected Int but got Array ([])',
        '.push on an element';
    refuses { $s<a>.push(1) },
        'Type check failed in assignment to $s; expected Int but got Hash ({})',
        '.push on a hash element';
    sub sigilless(\x) { x[0] = 1 }
    refuses { sigilless($s) },
        'Type check failed in assignment to $s; expected Int but got Array ([])',
        'an element of a sigilless parameter';
    is-deeply $s, Int, 'the variable stays undefined';
    sub read-only($x) { $x<a>.push(1) }
    dies-ok { read-only(Any) }, '.push on an element of a read-only parameter';
}

{
    my $s;
    given $s { $_[1] = 1 }
    is-deeply $s, [Any, 1], 'an untyped variable vivifies through $_';
    my $g;
    given $g<a> { $_ = 1 }
    is-deeply $g, {a => 1}, 'given on an element of an undefined variable';
    my $n;
    given $n<a>[1] { $_ = 1 }
    is-deeply $n, {a => [Any, 1]}, 'and on a nested one';
    my $r;
    given $r<a> { my $x = $_ }
    is-deeply $r, Any, 'reading $_ vivifies nothing';
}

{
    sub rw($x is rw) { $x = 1 }
    sub raw(\x) { x }
    my $s;
    rw($s<a>);
    is-deeply $s, {a => 1}, 'an is rw parameter vivifies the element it binds';
    my $k = 2;
    my $t;
    rw($t[$k]);
    is-deeply $t, [Any, Any, 1], 'at a computed index';
    my $u;
    raw($u<a>);
    is-deeply $u, Any, 'a parameter nothing writes to does not';
}

{
    my Array[Int] $s;
    $s.push(1);
    is $s.raku, 'Array[Int].new(1)', '.push makes the variable\'s own Array type';
    dies-ok { $s.push('a') }, 'which checks its elements';
    my Hash[Hash[Int]] $h;
    $h<a><b> = 1;
    is $h<a>.^name, 'Hash[Int]', 'a nested store makes the element\'s own type';
    dies-ok { $h<a><c> = 'x' }, 'which checks its elements';
    my Array[Array[Int]] $a;
    $a[1][0] = 1;
    is $a[1].^name, 'Array[Int]', 'an array of arrays';
    my Hash[Hash[Int]] %d;
    %d<a><b><c> = 1;
    is %d<a>.^name, 'Hash[Hash[Int]]', 'three levels: the first';
    is %d<a><b>.^name, 'Hash[Int]', 'three levels: the second';
    my Hash[Array[Int]] $p;
    $p<a>.push(1);
    is $p<a>.^name, 'Array[Int]', '.push on an element of a typed hash';
}

{
    my $t = Mu;
    dies-ok { $t[0] = 1 }, 'Mu has no elements to vivify';
    dies-ok { $t<a> = 1 }, 'by key either';
}

done-testing;

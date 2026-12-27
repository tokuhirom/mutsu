use Test;

# `$x := 3` makes `$x` read-only. A sub or a block that binds the variable
# to a container makes it writable everywhere, and the other way round (#25122).

plan 17;

{
    my $x := 3;
    sub to-container { $x := my $ = 5 }
    dies-ok { $x = 6 }, 'a variable bound to a value is read-only';
    to-container;
    $x = 6;
    is $x, 6, 'a sub that binds it to a container makes it writable';
    $x++;
    is $x, 7, 'for ++ as well';
    $x += 2;
    is $x, 9, 'and for +=';
    $x := 9;
    dies-ok { $x = 6 }, 'a value bound outside makes it read-only again';
}

{
    my $x := 3;
    my $block = { $x := my $ = 5 };
    $block();
    $x = 6;
    is $x, 6, 'a block in a variable';
}

{
    my $x := 3;
    (1,).map({ $x := my $ = 5 }).eager;
    $x = 6;
    is $x, 6, 'the block of a map';
}

{
    my $x := 3;
    sub to-value { $x := 4 }
    to-value;
    dies-ok { $x = 6 }, 'a sub that binds it to another value leaves it read-only';
    is $x, 4, 'and the value is the new one';
}

{
    my $x = 3;
    sub to-value-too { $x := 7 }
    $x = 4;
    is $x, 4, 'a writable variable stays so until the sub is called';
    to-value-too;
    dies-ok { $x = 6 }, 'the call makes it read-only';
}

sub again {
    my $x := 3;
    sub inner { $x := my $ = 5 }
    inner;
    $x = 6;
    $x
}
is again, 6, 'in a sub';
is again, 6, 'and in its second call';

{
    my $a := my $b = 3;
    sub unused { $a := my $ }
    sub takes($a) { $a = 5 }
    dies-ok { takes $a }, 'a parameter of that name stays read-only';
    dies-ok { for $a -> $a { $a = 5 } }, 'and so does a loop variable';
    is $b, 3, 'and nothing was written';
}

class Counter {
    my $x := 3;
    method rebind { $x := my $ = 5 }
    method write  { $x = 6; $x }
}
Counter.rebind;
is Counter.write, 6, 'a variable of a class body, rebound by a method';

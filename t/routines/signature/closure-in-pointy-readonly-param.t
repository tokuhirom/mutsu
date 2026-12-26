use Test;

# A closure cannot assign to the read-only parameter of the pointy block that
# makes it, whether or not the block runs on the light closure call (#24489).

plan 17;

sub run-it(&c) { c(); 7 }

{
    my &b = -> $v { my $x = run-it({ $v = 1 }); $v };
    throws-like { b(42) }, X::AdHoc, message => /:i 'readonly variable'/,
        'an assignment dies';
}
{
    my &b = -> $v { my $x = run-it({ $v++ }); $v };
    dies-ok { b(42) }, '++ dies';
}
{
    my &b = -> $v { my $x = run-it({ $v += 2 }); $v };
    dies-ok { b(42) }, '+= dies';
}
{
    my &b = -> $v { my $x = run-it({ $v .= succ }); $v };
    dies-ok { b(42) }, '.= dies';
}
{
    my &b = -> $v { my $x = run-it({ run-it({ $v = 1 }) }); $v };
    dies-ok { b(42) }, 'from a closure in a closure';
}
{
    my &b = -> $v, $w { my $x = run-it({ $w = 1 }); $w };
    dies-ok { b(42, 3) }, 'the second parameter';
}
{
    my &b = -> Int $v { my $x = run-it({ $v = 1 }); $v };
    dies-ok { b(42) }, 'a typed parameter';
}
{
    my &b = -> $v = 3 { my $x = run-it({ $v = 1 }); $v };
    dies-ok { b() }, 'a parameter with a default';
}
{
    my @kept;
    my &b = -> $v { @kept.push({ $v = 3 }); my $x = run-it({ 1 }); $v };
    b(3);
    dies-ok { @kept[0]() }, 'a closure called after the block returned';
}
{
    my &b = -> ($v, $w) { my $x = run-it({ $w = 1 }); $w };
    throws-like { b((42, 3)) }, X::AdHoc, message => /:i 'readonly variable'/,
        'a part of a destructured parameter';
}
{
    my &b = -> $z, ($v, $w) { my $x = run-it({ $z = 1 }); $z };
    throws-like { b(1, (42, 3)) }, X::AdHoc, message => /:i 'readonly variable'/,
        'a parameter beside a destructured one';
}

# What is writable stays writable.
{
    my &b = -> $v is copy { my $x = run-it({ $v = 1 }); $v };
    is b(42), 1, 'is copy';
}
{
    my $q = 5;
    my &b = -> $v is rw { my $x = run-it({ $v = 1 }); $v };
    b($q);
    is $q, 1, 'is rw';
}
{
    my $v = 1;
    sub outer-write { $v = 8 }
    my &b = -> $v { my $x = run-it({ outer-write(); $v }); $v };
    is b(3), 3, 'the parameter hides an outer variable of its name';
    is $v, 8, '... which a routine called from the closure can still write';
}
{
    my &b = -> @v { my $x = run-it({ @v.push(3) }); @v.elems };
    is b([1, 2]), 3, 'the elements of an array parameter';
}
{
    my &b = -> ($v, $w) { my $x = run-it({ $v + $w }); $v + $w };
    is b((4, 2)), 6, 'the parts of a destructured parameter are readable';
}

use Test;

# A declaration's `.=` takes a quoted method name, as `."name"(...)` does
# (#20461).

plan 5;

class Maker {
    has $.n;
    method from-str($s, $f) { Maker.new(n => "$s/$f") }
    method plain() { Maker.new(n => 'plain') }
}

{
    my Maker $m .= 'plain'();
    is $m.n, 'plain', 'a single-quoted method name';
}

{
    my Maker $m .= "from-str"('x', 1);
    is $m.n, 'x/1', 'a double-quoted method name with arguments';
}

{
    my $meth = 'from-str';
    my Maker $m .= "$meth"('y', 2);
    is $m.n, 'y/2', 'an interpolated method name';
}

{
    my $up = 'uc';
    my $s = 'ab';
    my $t = $s;
    $t .= "$up"();
    is $t, 'AB', 'the statement form still works';
}

throws-like 'my $z .= "uc";', X::Comp, 'a quoted name needs parenthesized arguments';

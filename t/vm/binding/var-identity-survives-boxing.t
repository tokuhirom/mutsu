use Test;

# ADR-21433 (#21433): a variable's `.VAR` identity is one container for the
# variable's whole life. A `.VAR` taken before an escaping closure captures
# and writes the variable agrees with one taken after (the slot is boxed at
# its declaration), and `$a := $b` makes `$a.VAR` name `$b`'s container.

plan 14;

{
    my $a = 1;
    my $before = $a.VAR.WHICH;
    my &c = { $a = 5 };
    is $a.VAR.WHICH, $before, '.VAR.WHICH is the same before and after an escaping closure';
    c();
    is $a.VAR.WHICH, $before, 'and after the closure writes the variable';
    my &peek = { $a.VAR.WHICH };
    is peek(), $before, 'a closure sees the same container';
}

sub in-a-sub {
    my $x = 1;
    my $p = $x.VAR.WHICH;
    my &k = { $x++ };
    $p eq $x.VAR.WHICH
}
ok in-a-sub(), 'the same inside a sub';

{
    my $a = 1;
    my &c = { $a = 5 };
    my $b = 2;
    $a := $b;
    is $a.VAR.WHICH, $b.VAR.WHICH, 'after := the name reflects the bound container';
    is $a.VAR.name, '$b', '.VAR.name after := is the bound variable';
    ok $a =:= $b, '=:= agrees';
}

{
    my $a = 1;
    my $b = 2;
    my $w = $a.VAR.WHICH;
    $a := $b;
    isnt $a.VAR.WHICH, $w, 'a rebind moves the name to another container';
}

{
    my $x := 5;
    is $x.VAR.^name, 'Int', 'a name bound to a value still has no container';
}

{
    my @w;
    { my $x = 1; @w.push: $x.VAR.WHICH; @w.push: $x.VAR.WHICH }
    { my $x = 2; my &c = { $x = 3 }; c(); @w.push: $x }
    is @w[0], @w[1], 'a captured same-named $x in a sibling block keeps this one stable';
    is @w[2], 3, 'and the captured one still works';
}

{
    my %seen;
    my $v = 0;
    %seen{$v.VAR.WHICH}++;
    my &bump = { $v++ };
    bump();
    %seen{$v.VAR.WHICH}++;
    is %seen.elems, 1, 'a hash keyed by .VAR.WHICH collects one key';
}

# A `:=` alias that is reflected and captured keeps the source's name on the
# shared container (first name wins), and still writes through to it.
{
    my $y = 1;
    my $t := $y;
    my $n = $t.VAR.name;
    my &f = { $t = 10 };
    f();
    is $y.VAR.name, '$y', 'boxing a reflected alias does not rename the source';
    is $y, 10, 'the captured alias still writes the source';
}

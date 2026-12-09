use Test;

# ADR-11276 §9.221: `Pair.freeze`, `Deprecation.report` and `Mu.return` are
# answered by their rows on every call path; the VM's method-call entries no
# longer carry by-name copies. Expectations are rakudo 2026.11's.

plan 9;

{
    my $x = 1;
    my $p = Pair.new('a', $x);
    is $p.freeze, 1, 'freeze answers the value';
    $x = 5;
    is $p.value, 1, 'a frozen pair keeps its value';
    is (a => 2).freeze, 2, 'freeze of a pair with no binding';
    my $m = 'freeze';
    my $q = (b => 3);
    is $q."$m"(), 3, 'freeze through a dynamic name';
}

{
    sub g { 42.return; 7 }
    is g(), 42, 'return carries the invocant';
    sub h { Int.return; 7 }
    is h(), Int, 'return of a type object';
    sub k { my $m = 'return'; 'x'."$m"(); 1 }
    is k(), 'x', 'return through a dynamic name';
    sub j { any(1, 2).return; 5 }
    is j().raku, 'any(1, 2)', 'a junction returns whole, without autothreading';
}

nok Deprecation.report.defined, 'Deprecation.report with nothing deprecated';

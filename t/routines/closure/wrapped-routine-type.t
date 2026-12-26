use v6;
use Test;

# rakudo mixes the role `Routine::Wrapped` into a routine on its first `.wrap`.

plan 26;

{
    sub f { 1 }
    is &f.^name, "Sub", "a sub is a Sub";
    my $held = &f;
    my $handle = &f.wrap({ 2 });
    is &f.^name, 'Sub+{Routine::Wrapped}', "... and has the role once wrapped";
    is $held.^name, 'Sub+{Routine::Wrapped}', "... also through a reference taken before";
    is &f.WHAT.gist, '(Sub+{Wrapped})', ".WHAT shows it";
    is &f.WHAT.raku, 'Sub+{Routine::Wrapped}', "... and its .raku";
    is &f.^mro.map(*.^name).join(" "), 'Sub+{Routine::Wrapped} Sub Routine Block Code Any Mu',
        "it heads the .^mro";
    like &f.raku, /^ 'sub f' .* '#`(Sub+{Routine::Wrapped}|'/, ".raku of the sub names the type";
    ok &f ~~ Sub, "it is still a Sub";
    ok $held === &f, "... and the same object";
    is f(), 2, "... that runs its wrapper";
    &f.wrap({ 3 });
    is &f.^name, 'Sub+{Routine::Wrapped}', "a second wrapper adds nothing";
    &f.unwrap($handle);
    is &f.^name, 'Sub+{Routine::Wrapped}', "the type stays after .unwrap";
}

{
    sub typed(Int $x --> Int) { $x }
    &typed.wrap(-> |c { callsame });
    is &typed.^name, 'Sub+{Callable[Int]}+{Routine::Wrapped}', "a return type comes first";
    is &typed.WHAT.raku, 'Sub+{Callable[Int]}+{Routine::Wrapped}', "... in .WHAT too";
    is typed(4), 4, "... and the call works";
}

{
    role R { }
    sub both(--> Int) { 1 }
    &both does R;
    is &both.^name, 'Sub+{Callable[Int]}+{R}', "a role joins a sub with a return type";
    is &both.WHAT.gist, '(Sub+{Callable[Int]}+{R})', "... in .WHAT too";
    is &both.^mro.map(*.^name).join(" "),
        'Sub+{Callable[Int]}+{R} Sub+{Callable[Int]} Sub Routine Block Code Any Mu', "... and in .^mro";
}

{
    my regex g { D }
    is &g.^name, "Regex", "a regex is a Regex";
    &g.wrap(-> |c { callsame });
    is &g.^name, 'Regex+{Routine::Wrapped}', "... and has the role once wrapped";
}

{
    class A { method m { 1 } }
    A.^find_method("m").wrap(-> |c { 2 });
    is A.^find_method("m").^name, 'Method+{Routine::Wrapped}', "a method has the role once wrapped";
    is A.new.m, 2, "... and runs its wrapper";
}

# `.assuming` of a wrapped routine hands its wrapper all arguments.
{
    sub sum($x, $y, :$z = 0) { $x + 10 * $y + 100 * $z }
    &sum.wrap(sub ($x, $y, *%n) { callwith($x + 1, $y, |%n) });
    is &sum.assuming(3)(1), 14, "a primed wrapped sub";
    is &sum.assuming(*, 3)(1), 32, "... with an open place";
    is &sum.assuming(1, 2, :z(3))(), 322, "... with a named argument";
    is (1, 2).map(&sum.assuming(1)).join(" "), "12 22", "... called by .map";
}

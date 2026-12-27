use Test;

# What `temp` and `let` accept, and what they put back.

plan 25;

{
    my @a = 1, 2, 3;
    throws-like { temp @a[0, 1] }, X::Localizer::NoContainer, 'temp refuses an array slice';
    throws-like { temp @a[0 .. 1] = 5, 6 }, X::Localizer::NoContainer, 'and one by a range';
    is-deeply @a, [1, 2, 3], 'the array is as before';
    my %h = a => 1, b => 2;
    throws-like { temp %h<a b> }, X::Localizer::NoContainer, 'temp refuses a hash slice';
    throws-like { let %h<a b> = 5, 6 }, X::Localizer::NoContainer, 'let too';
    is-deeply %h, {a => 1, b => 2}, 'and no key is added';
    { temp %h< a > = 5; is %h<a>, 5, 'one word is one key'; }
    is %h<a>, 1, 'and it is put back';
}

{
    my int $n = 1;
    throws-like { temp $n = 2 }, X::Localizer::NoContainer, 'a native variable has no container';
    my @list := (1, 2);
    throws-like { temp @list }, X::Localizer::NoContainer, 'nor has a List';
    my %map := Map.new((a => 1));
    throws-like { temp %map }, X::Localizer::NoContainer, 'nor a Map';
}

{
    my class A {
        has @.l is rw = 1, 2;
        has %.h is rw = a => 1;
    }
    my $o = A.new;
    { temp $o.l = 5, 6; is-deeply $o.l, [5, 6], 'an array attribute is assigned'; }
    is-deeply $o.l, [1, 2], 'and put back';
    { temp $o.h = (b => 2); is-deeply $o.h, {b => 2}, 'a hash attribute is assigned'; }
    is-deeply $o.h, {a => 1}, 'and put back';
}

{
    my $stored = 1;
    my $proxy := Proxy.new(FETCH => { $stored }, STORE => -> $, $new { $stored = $new });
    { temp $proxy = 5; is $stored, 5, 'temp stores through a Proxy'; }
    is $stored, 1, 'and puts back through it';
}

{
    my $r = [1, 2];
    { temp @($r) = 5, 6, 7; is-deeply $r, [5, 6, 7], 'temp @($r) assigns a list'; }
    is-deeply $r, [1, 2], 'and puts the elements back';
    { temp @$r = 5; is-deeply $r, [5], 'temp @$r assigns one item'; }
    { temp @($r)[0] = 9; is-deeply $r, [9, 2], 'an element of @($r)'; }
    is-deeply $r, [1, 2], 'is put back';
    my $h = {a => 1};
    { temp %$h = b => 2; is-deeply $h, {b => 2}, 'temp %$h'; }
    is-deeply $h, {a => 1}, 'is put back';
    { let @$r = 5; Nil }
    is-deeply $r, [1, 2], 'let @$r puts back when the block fails';
}

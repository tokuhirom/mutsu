use Test;

# `.AT-KEY` on a missing key answers a container that vivifies the whole
# path on its first write, also when the call is chained, made through a
# sigilless binding, or collected into a List (#21875).

plan 9;

{
    my %h;
    %h.AT-KEY('a').AT-KEY('b') = 1;
    is-deeply %h, %(a => %(b => 1)), 'chained .AT-KEY assignment vivifies both levels';
}

{
    sub f(\S) is raw { S.AT-KEY('a').AT-KEY('b') }
    my %h;
    f(%h) = 2;
    is-deeply %h, %(a => %(b => 2)), 'chained .AT-KEY through a raw parameter';
}

{
    sub c(\S) is raw { S.AT-KEY('y') }
    my %h;
    c(%h.AT-KEY('x')) = 3;
    is-deeply %h, %(x => %(y => 3)), 'a missing element passed to a sigilless parameter';
}

{
    my %h;
    my \u = %h.AT-KEY('x');
    my \v = u.AT-KEY('y');
    v = 4;
    is-deeply %h, %(x => %(y => 4)), '.AT-KEY on a sigilless binding of a missing element';
}

{
    sub g(\S, \i, int $d) is raw { $d < 2 ?? g(S.AT-KEY(i), i, $d + 1) !! S.AT-KEY(i) }
    my %h;
    g(%h, 'k', 0) = 5;
    is-deeply %h, %(k => %(k => %(k => 5))), 'recursive descent vivifies every level';
}

{
    my %h;
    %h.AT-KEY('a') = 6;
    is %h<a>, 6, 'single-level .AT-KEY assignment still works';
    nok %h<b>:exists, 'reading .AT-KEY of a missing key creates nothing';
}

{
    multi sub postcircumfix:<{|| }>(\SELF, \i) is raw { (SELF.AT-KEY(i[0]).AT-KEY(i[1]),) }
    my %h;
    my @path = <p q>;
    %h{||@path} = 7;
    is-deeply %h, %(p => %(q => 7)), 'a List of element containers assigns through them';
}

{
    my %oh{Any};
    my $o = class :: {}.new;
    my \r = %oh.AT-KEY($o);
    r = 8;
    is %oh{$o}, 8, '.AT-KEY of a missing object-hash key is assignable';
}

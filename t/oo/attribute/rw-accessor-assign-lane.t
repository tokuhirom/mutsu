use Test;

# `$obj.attr = v` through a plain generated `is rw` accessor takes a VM lane
# that skips the general call ladder. Each case below must behave exactly as
# the general lvalue path does, including when a later declaration or a wrap
# changes what the accessor is.

plan 16;

class P { has $.any is rw; has int16 $.small is rw; has Str $.name is rw;
          has Int $.pos is rw where * > 0; has $.ro }

{
    my $p = P.new;
    for ^3 { $p.any = $_ }
    is $p.any, 2, 'repeated store in a loop keeps the last value';
    is ($p.any = 7), 7, 'the assignment answers the stored value';
}

{
    my $p = P.new;
    $p.small = 40000;
    is $p.small, 40000 - 65536, 'a native int16 attribute wraps the stored value';
    throws-like { $p.name = 42 }, X::TypeCheck::Assignment,
        'a typed attribute refuses a value of the wrong type';
    $p.name = 'ok';
    is $p.name, 'ok', 'a typed attribute takes a value of its type';
    throws-like { $p.pos = -1 }, X::TypeCheck::Assignment,
        'the attribute where clause is checked';
    dies-ok { $p.ro = 1 }, 'a non-rw accessor still refuses the store';
}

{
    my $p = P.new;
    my $q = P.new(any => 'inner');
    $p.any = $q;
    is $p.any.any, 'inner', 'an instance value is stored as is';
}

{
    sub set-it($o) { $o.any = 'via param' }
    my $p = P.new;
    set-it($p);
    is $p.any, 'via param', 'a store through a readonly parameter reaches the object';
}

{
    class Q { has $.x is rw;
              method copy-from($other) { $other.x = $!x; $.x } }
    my $a = Q.new(x => 1);
    my $b = Q.new(x => 2);
    is $a.copy-from($b), 1, 'a store to another object inside a method leaves self alone';
    is $b.x, 1, 'and reaches the other object';
}

{
    class R { has $.v is rw }
    class S is R { has $.w; method v() is rw { $!w } }
    my $s = S.new;
    $s.v = 3;
    is $s.w, 3, 'a subclass rw method in front of the accessor is honoured';
}

{
    class W { has $.v is rw }
    my $w = W.new;
    $w.v = 1 for ^3;
    my @log;
    W.^lookup('v').wrap(sub (|) is rw { @log.push('wrapped'); callsame });
    $w.v = 5;
    is $w.v, 5, 'the store still lands after the accessor is wrapped';
    ok @log.elems >= 1, 'a wrap added after the lane warmed up runs';
}

{
    class D { has $.v is rw is default(42) }
    my $d = D.new;
    $d.v = 1;
    $d.v = Nil;
    is $d.v, 42, 'Nil restores the attribute default';
}

{
    class B { has $.v is rw; method bind-to(\x) { $!v := x } }
    my $b = B.new;
    my $other = 10;
    $b.bind-to($other);
    $b.v = 11;
    is $other, 11, 'a store to a bound attribute writes through the binding';
}

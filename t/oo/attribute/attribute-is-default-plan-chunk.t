use Test;

# The argument of `is default(...)` on a class attribute is evaluated once,
# while the program compiles (#24050): a constant or a `BEGIN` value is known
# there, a `my` variable has no value yet, in every registration of the class.

# Non-literal is-default expression on a class attribute.
{
    constant BASE = 10;
    class WithComputedDefault {
        has $.x is default(BASE + 5) is rw;
    }
    my $obj = WithComputedDefault.new;
    is $obj.x, 15, 'is default(...) with a non-literal expr evaluates correctly';
    $obj.x = Nil;
    is $obj.x, 15, 'assigning Nil restores the computed default';
}

# The same declaration site re-registered across loop iterations keeps the one
# value; the loop variable had none when it was computed.
{
    my @firsts;
    my @restored;
    for 1..3 -> $n {
        my class Repeated {
            has $.y is default($n) is rw;
        }
        my $obj = Repeated.new;
        @firsts.push($obj.y);
        $obj.y = 5;
        $obj.y = Nil;
        @restored.push($obj.y);
    }
    is-deeply @firsts, [Any, Any, Any],
        'is default(...) does not see the loop variable of a registration';
    is-deeply @restored, [Any, Any, Any],
        'nor does the value that Nil restores';
}

# `is default(...)` alongside an explicit `=` initializer: the initializer
# wins on construction, the is-default value wins after Nil is assigned.
{
    class WithBoth {
        has $.z is default(BEGIN 7 * 2) is rw = 1;
    }
    my $obj = WithBoth.new;
    is $obj.z, 1, 'explicit initializer wins over is default(...) on construction';
    $obj.z = Nil;
    is $obj.z, 14, 'is default(...) wins after Nil is assigned';
}

# A role attribute's `is default(...)` still evaluates correctly (not
# migrated to a precompiled chunk in this slice — role attribute defaults are
# deferred to composition time via the Expr-valued registry table, ADR-0019
# D2c-3), so this is a regression guard that the class-side change didn't
# disturb it. (Nil-restore of a role-composed attribute's `is default(...)`
# is a separate, pre-existing bug — reproduces identically before this
# change — and is out of scope here.)
{
    role R {
        has $.w is default(21) is rw;
    }
    class Consumer does R { }
    my $obj = Consumer.new;
    is $obj.w, 21, 'role attribute is default(...) still evaluates at composition/construction';
}

done-testing;

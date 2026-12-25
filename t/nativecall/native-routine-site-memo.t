use Test;
use NativeCall;

# A call site that reached an `is native` routine goes to it directly on its
# next calls (#22471). Whatever changes what the name means, or what the
# routine does, has to be seen by the same site.

plan 22;

sub abs(int32 --> int32) is native { * }
sub cabs(num64 --> num64) is native('m', v6) is symbol('fabs') { * }
sub strlen(Str --> size_t) is native { * }
sub frexp(num64, int32 is rw --> num64) is native('m', v6) { * }
sub qsort(CArray[int32], size_t, size_t, &cmp (Pointer, Pointer --> int32)) is native { * }
module Rounding {
    our sub c-floor(num64 --> num64) is native('m', v6) is symbol('floor') { * }
    our sub c-ceil(num64 --> num64) is native('m', v6) is symbol('ceil') { * }
}

# One site, many calls, changing arguments.
is (1 .. 5).map({ cabs(-$_.Num) }).join(','), '1,2,3,4,5', 'a site called with changing arguments';
{
    my @r;
    for 'a', 'bcd', 'ef' -> $s { @r.push: strlen($s) }
    is @r.join(','), '1,3,2', 'a Str argument in a variable';
}

# The argument count is checked on every call.
sub call-with(\args) { cabs(|args) }
is call-with([-2e0]), 2e0, 'a slip argument';
dies-ok { call-with([1e0, 2e0]) }, 'too many slipped arguments';
is call-with([-3e0]), 3e0, 'and the site works again';

# A native parameter takes no Junction, before and after a plain call.
{
    my @seen;
    for -1e0, (-2e0 | -3e0), -4e0 -> Mu $x {
        @seen.push: (try cabs($x)) // 'refused';
    }
    is @seen.join(','), '1,refused,4', 'a Junction argument is refused';
}

# An `is rw` parameter writes back on every call.
{
    my @e;
    for 8e0, 1024e0, 3e0 -> $n {
        my int32 $exp = 0;
        frexp($n, $exp);
        @e.push: $exp;
    }
    is @e.join(','), '4,11,2', 'an out parameter is written on every call';
}

# A lexical of the same name hides the routine; another block does not see it.
{
    sub outer-site { cabs(-9e0) }
    is outer-site(), 9e0, 'the routine';
    {
        my &cabs = -> $x { 'lexical' };
        is cabs(-9e0), 'lexical', 'a lexical &name in the calling block';
        is outer-site(), 9e0, 'a caller lexical is not seen by the callee';
    }
    is outer-site(), 9e0, 'the routine again';
}
sub by-parameter(&cabs) { cabs(-1e0) }
is by-parameter({ 'param' }), 'param', 'an &-parameter of the same name';
is by-parameter(&cabs), 1e0, 'the routine passed as the parameter';
is by-parameter({ 'again' }), 'again', 'and another callable after it';

# Two packages, two routines of one name.
class A { our sub f(num64 --> num64) is native('m', v6) is symbol('floor') { * }; method go($x) { f($x) } }
class B { our sub f(num64 --> num64) is native('m', v6) is symbol('ceil') { * }; method go($x) { f($x) } }
is (A, B, A, B).map(*.go(1.5e0)).join(','), '1,2,1,2', 'the same name in two packages';

role Caller { method call-f($x) { self.go($x) } }
is (A but Caller).call-f(2.5e0), 2e0, 'through a role';

# A callback argument.
{
    my $n = 0;
    for ^2 {
        my $a = CArray[int32].new(3, 1, 2);
        qsort($a, 3, 4, -> $x, $y { $n++; nativecast(Pointer[int32], $x).deref <=> nativecast(Pointer[int32], $y).deref });
        is $a.list.join(','), '1,2,3', "a callback argument, call {$_ + 1}";
    }
    ok $n >= 4, 'the callback ran each time';
}

# Threads share the calling code.
{
    sub threaded($x) { cabs($x) }
    my @r = await (^4).map: -> $t { start { my $s = 0e0; $s += threaded(-$t.Num) for ^50; $s } };
    is @r.join(','), '0,50,100,150', 'the same site from several threads';

    # Each thread reaches a site of its own first, then the other's. A
    # qualified name has no `&name` in scope that could tell them apart.
    sub down($x) { Rounding::c-floor($x) }
    sub up($x) { Rounding::c-ceil($x) }
    Rounding::c-floor(0e0);
    Rounding::c-ceil(0e0);
    my @first = Promise.new, Promise.new;
    my @orders = await (^2).map: -> $t {
        start {
            my $ok = True;
            $ok &&= ($t ?? up(1.5e0) == 2 !! down(1.5e0) == 1) for ^3;
            @first[$t].keep;
            await @first[1 - $t];
            $ok &&= up(1.5e0) == 2 && down(1.5e0) == 1 for ^3;
            $ok
        }
    };
    ok @orders.all, 'a site another thread reached first';
}

is abs(-5), 5, 'a routine named like a core one';

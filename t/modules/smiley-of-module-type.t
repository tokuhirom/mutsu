use Test;

# Inside a module, `Foo:D` of a type declared there is a type of its own, not
# `Foo` (#24543).
plan 21;

module Q {
    class Bar { method defined-self { self ~~ Bar:D } }
    role R { }
    class C does R { }
    class Sub is Bar { }
    enum E <a b>;
    our sub is-d($x) { $x ~~ Bar:D }
    our sub is-u($x) { if $x ~~ Bar:U { 1 } else { 0 } }
    our sub which($x) { given $x { when Bar:D { 'D' }; when Bar:U { 'U' }; default { '-' } } }
    multi sub m(Bar:D) { 'D' }
    multi sub m(Bar:U) { 'U' }
    our sub call-m($x) { m($x) }

    nok Bar ~~ Bar:D, 'a type object is no Bar:D';
    ok Bar.new ~~ Bar:D, '... and an instance is';
    ok Bar ~~ Bar:U, 'a type object is a Bar:U';
    nok Bar.new ~~ Bar:U, '... and an instance is not';
    is (Bar:D).^name, 'Q::Bar:D', 'the name of Bar:D';
    is (Bar:U).^name, 'Q::Bar:U', 'the name of Bar:U';
    nok C ~~ R:D, 'a role';
    ok C.new ~~ R:D, '... with an instance';
    nok Sub ~~ Bar:D, 'a subclass';
    nok E ~~ E:D, 'an enum';
    ok a ~~ E:D, '... with a value';
    is [Bar, Bar.new].grep(Bar:D).elems, 1, 'as a matcher of .grep';
}

is (Q::is-d(Q::Bar), Q::is-d(Q::Bar.new)), (False, True), 'in a sub of the module';
is (Q::is-u(Q::Bar), Q::is-u(Q::Bar.new)), (1, 0), '... as a condition';
is (Q::which(Q::Bar), Q::which(Q::Bar.new), Q::which(1)), <U D ->, '... in when';
is (Q::call-m(Q::Bar), Q::call-m(Q::Bar.new)), <U D>, '... in multi candidates';
is (Q::Bar.defined-self, Q::Bar.new.defined-self), (False, True), '... in a method';

# The class of a lexical package.
{
    my class O { class In { } }
    my package P {
        class In { }
        nok In ~~ In:D, 'a class of a `my package`: the type object';
        ok In.new ~~ In:D, '... and an instance';
        ok In.new ~~ In, '... without a smiley';
        sub f(In:D $x) { 'f' }
        is f(In.new), 'f', '... in a signature';
    }
}

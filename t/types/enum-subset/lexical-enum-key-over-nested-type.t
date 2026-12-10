use Test;

# A `my enum` key is a lexical name: inside a method of a class that also
# declares a nested type of the same spelling, the bare name is the enum key,
# in the method body and in every closure written there (HTTP::Request::Supply:
# `my enum <RequestLine Header Body Close>` next to its `class Body`).

plan 7;

class P {
    class Body { }
    method direct {
        my enum <RequestLine Body Close>;
        Body
    }
    method in-closure {
        my enum <RequestLine Body Close>;
        my $f = { Body };
        $f()
    }
    method compare {
        my enum <RequestLine Body Close>;
        my $expect = RequestLine;
        $expect != Body
    }
    method in-supply {
        supply {
            my enum <RequestLine Body Close>;
            my $expect = Body;
            whenever Supply.from-list(1) { emit $expect == Body }
        }
    }
    method nested-type { Body }
}

isa-ok P.direct, Int, 'a method body reads its own enum key';
is +P.direct, 1, 'the enum key has its value';
is +P.in-closure, 1, 'a closure reads the enclosing enum key';
ok P.compare, 'numeric comparison against the enum key';
my @seen;
react { whenever P.in-supply -> $v { @seen.push: $v } }
is-deeply @seen, [True], 'a whenever inside a supply reads the enum key';
ok P.nested-type === P::Body, 'without the enum the nested type answers';

module Q {
    class Body { }
    our sub f { my enum <A Body>; +Body }
}
is Q::f(), 1, 'a sub in a module reads its own enum key over the module type';

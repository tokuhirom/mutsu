use Test;

# A handler that runs because another handler threw writes the variables of its
# own frame: a readonly parameter of that name in a frame above it is not in
# its way (#26116).

plan 4;

class Thrower {
    method fail-with($e) { die "x$e" }
    method direct($e) { { CATCH { default { self.fail-with(5) } }; self.fail-with(1) } }
    method rethrown($e) { { CATCH { default { .rethrow } }; self.fail-with(2) } }
    method in-a-handler($e) {
        CATCH { default { { CATCH { default { self.fail-with(4) } }; self.fail-with(3) } } }
        self.fail-with(1)
    }
}

sub caught(&code) {
    my $e;
    { CATCH { default { $e = .message } }; code }
    $e
}

is caught({ Thrower.direct(3) }), 'x5', 'the handler calls a method that throws';
is caught({ Thrower.direct(3) }), 'x5', 'a second time';
is caught({ Thrower.rethrown(3) }), 'x2', 'the handler throws its exception again';
is caught({ Thrower.in-a-handler(3) }), 'x4', 'a handler in a handler';

use Test;

plan 5;

# `.throw` and `die $exception` stamp the exception with the frames of the
# site that throws it, also when it was thrown before; `.rethrow` keeps the
# frames it has (#20191). Each expected value is rakudo 2026.11's.

sub bt($ex) { $ex.backtrace.list.map({ "{.subname}:{.line}" }).join(' ') }

class E is Exception { has $.message }

sub throws($e) { $e.throw }
sub dies($e) { die $e }
sub rethrows($e) { $e.rethrow }

my $e = E.new(message => 'y');
try { $e.throw; CATCH { default { } } }
try {
    throws($e);
    CATCH { default { like bt($_), /^ 'throw:65 throws:13 '/, '.throw re-stamps' } }
}
try {
    dies($e);
    CATCH { default { like bt($_), /^ 'throw:65 die:253 dies:14 '/, 'die $e re-stamps' } }
}

my $x = X::AdHoc.new(payload => 'p');
try { $x.throw; CATCH { default { } } }
try {
    throws($x);
    CATCH { default { like bt($_), /^ 'throw:65 throws:13 '/, 'a core exception too' } }
}

my $r = E.new(message => 'r');
try { $r.throw; CATCH { default { } } }
try {
    rethrows($r);
    CATCH { default { unlike bt($_), /'rethrows:'/, '.rethrow keeps the first frames' } }
}

# `throw($backtrace)` throws with the backtrace it is given.
try {
    my $first;
    try { E.new(message => 'f').throw; CATCH { default { $first = .backtrace } } }
    E.new(message => 'g').throw($first);
    CATCH { default { is .backtrace.list.elems, $first.list.elems, 'throw($backtrace) keeps the one given' } }
}

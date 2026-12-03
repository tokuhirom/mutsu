use Test;

# ADR-19969: a `die` inside a callback a built-in runs (map, grep, first, an
# EVAL) reaches the CATCH outside it at the throw site, so `.resume` continues
# the callback instead of abandoning the whole call (#19969, ParaSeq's
# resuming `:catch`). Each call is made eager, so the callback runs inside the
# handler's scope. Every row is checked against rakudo.

plan 14;

my @log;

sub resumed(&code) {
    @log = ();
    my $r = code();
    CATCH { default { @log.push: .message; .resume } }
    $r
}

is-deeply resumed({ (^5).grep({ die "g" if $_ == 2; True }).eager.List }), (0, 1, 2, 3, 4),
    'grep: the callback resumes and keeps the element';
is-deeply @log, ['g'], '... the handler ran once';
is-deeply resumed({ (^3).map({ die "m" if $_ == 1; $_ }).eager.List }), (0, 1, 2),
    'map: the callback resumes';
is-deeply resumed({ (^3).map({ (^2).map({ die "n" if $_ == 1; $_ }).eager.List }).eager.List }),
    ((0, 1), (0, 1), (0, 1)), 'a map nested in a map';
is @log.elems, 3, '... the handler ran once per inner throw';
is resumed({ (^3).first({ die "f" if $_ == 0; $_ > 1 }) }), 2, 'first';
is resumed({ (^3).map({ die "e" if $_ == 1; $_ }).eager.elems }), 3, '.eager';
is resumed({ EVAL q[die "v"; "after"] }), 'after', 'EVAL resumes after its die';

# A handler that runs a map itself, then resumes.
my @seen;
sub mapping-handler() {
    my $r = (^3).map({ die "x" if $_ == 0; $_ }).eager.List;
    CATCH { default { @seen.push: (^3).map(* * 2).sum; .resume } }
    $r
}
is-deeply mapping-handler(), (0, 1, 2), 'a handler that runs a map resumes the callback';
is-deeply @seen, [6], '... and saw its own map result';

# A handler that throws hands the new exception outward.
sub rethrowing() {
    my $r = (^2).map({ die "a" if $_ == 1; $_ }).eager.List;
    CATCH { default { die "replaced" } }
    $r
}
throws-like { rethrowing() }, X::AdHoc, message => 'replaced',
    'a handler that dies replaces the exception';

# A `dies-ok` block keeps its exception: the outer handler stays silent.
{
    my $outer = 0;
    dies-ok { (^2).map({ die "d" }).eager }, 'dies-ok still sees the die';
    is $outer, 0, '... and the resuming handler outside it did not run';
    CATCH { default { $outer++; .resume } }
}

# A handler that does not resume still abandons the statement.
sub abandoning() {
    my $after = 'not reached';
    (^3).map({ die "s" if $_ == 1; $_ }).eager;
    $after = 'reached';
    CATCH { default { } }
    $after
}
is abandoning(), Nil, 'a non-resuming handler leaves the block';

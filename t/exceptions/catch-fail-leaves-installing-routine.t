use Test;

# A `fail` inside a CATCH returns a Failure from the routine that installed
# the CATCH, even when the exception was thrown several calls deeper.

plan 6;

class Thrower { method boom { die "boom" } }
class NilMethod { method go(--> Nil) { Thrower.boom } }
class IntMethod { method go(--> Int) { Thrower.boom } }

my @trail;

sub via-nil-method {
    NilMethod.go;
    @trail.push: 'nil continued';
    CATCH { default { fail $_ } }
    True
}

sub via-int-method {
    my $r := IntMethod.go;
    @trail.push: 'int continued';
    CATCH { default { fail $_ } }
    True
}

my $r1 = via-nil-method();
isa-ok $r1, Failure, 'fail in CATCH leaves the routine past a --> Nil method';
is $r1.exception.message, 'boom', 'the Failure carries the original exception';

my $r2 = via-int-method();
isa-ok $r2, Failure, 'fail in CATCH leaves the routine past a --> Int method';
is-deeply @trail, [], 'neither routine ran on past the throw';

sub direct {
    die "near";
    CATCH { default { fail $_ } }
}
isa-ok direct(), Failure, 'fail in a CATCH of the throwing routine still fails it';

sub returning {
    NilMethod.go;
    CATCH { default { return 42 } }
    0
}
is returning(), 42, 'return in CATCH still leaves the installing routine';

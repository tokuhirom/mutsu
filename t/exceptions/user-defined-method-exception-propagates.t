use Test;

# #19945: an exception that a user-declared `.defined` throws propagates from
# every construct that asks for definedness through the `CallDefined` op:
# `*.defined`, `!*.defined`, `andthen`, `with`. The op used to answer the
# built-in definedness instead, so the enclosing CATCH resumed after the
# call (EEL's `t/36-presence-index.t`). Checked against rakudo.

plan 6;

class Explosive { method defined { die 'custom defined failure' } }
my $e = Explosive.new;

sub after-catch(&code) {
    my $resumed = False;
    {
        code();
        $resumed = True;
        CATCH { default { } }
    }
    $resumed
}

nok after-catch({ my &p = *.defined; p($e) }), '*.defined does not resume after its CATCH';
nok after-catch({ my &p = !*.defined; p($e) }), '!*.defined does not resume after its CATCH';
nok after-catch({ my $r = ($e andthen 1) }), 'andthen does not resume after its CATCH';
nok after-catch({ with $e { 1 } }), 'with does not resume after its CATCH';

throws-like { my &p = *.defined; p($e) }, X::AdHoc,
    message => /'custom defined failure'/, 'the exception is the method\'s own';

class Quiet { method defined { False } }
nok (*.defined)(Quiet.new), 'a user .defined that returns still answers';

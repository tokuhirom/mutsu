use Test;

plan 6;

# `die |@parts` slips the elements in as separate arguments, so the message
# joins them like `die "a", "b"` rather than spacing them like `die @parts`
# (#21719).

# Before any exception sets `$!`: a bare `die` would rethrow it.
my @none;
{ die |@none; CATCH { default { is .message, 'Died', 'an empty slip dies with Died' } } }

my @p = 'a', 'b';
{ die |@p; CATCH { default { is .message, 'ab', 'die |@array joins the elements' } } }
{ die |@p, 'c'; CATCH { default { is .message, 'abc', 'a slip followed by more arguments' } } }
{ die @p; CATCH { default { is .message, 'a b', 'die @array is one List argument' } } }

my $e = X::AdHoc.new(payload => 'zz');
{ die |($e,); CATCH { default { isa-ok $_, X::AdHoc, 'a slipped exception object is thrown as is' } } }

sub f { fail |@p }
is f().exception.message, 'ab', 'fail |@array joins the elements too';

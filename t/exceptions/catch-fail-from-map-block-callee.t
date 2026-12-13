use Test;

# `fail` in a routine's CATCH returns the Failure from that routine, even when
# the exception was thrown in a sub called from a `map` block. The handler
# runs at the throw site, and the `fail` used to stop at the first routine in
# between (`thrower`), which answered the Failure as its own return value: the
# map kept going and the routine ran on past its CATCH.
# (OpenAPI::Schema::Validate's `validate`.)

plan 6;

sub thrower { die "x" }

sub direct { thrower(); True; CATCH { default { fail $_ } } }
isa-ok direct(), Failure, 'a direct call to the thrower';

my $after = False;
sub via-map { (1,).map({ thrower() }).eager; $after = True; True; CATCH { default { fail $_ } } }
isa-ok via-map(), Failure, 'a thrower called from a map block';
nok $after, 'the routine did not run on past the throw';

sub via-map-return { (1,).map({ thrower() }).eager; True; CATCH { default { return 42 } } }
is via-map-return(), 42, 'return in the same CATCH still leaves the routine';

class X::Bad is Exception { method message { 'bad' } }
class Item { method check($v --> Nil) { die X::Bad.new unless $v ~~ Str } }
class Items {
    has $.item;
    method check($v --> Nil) { $v.map({ $!item.check($_) }); }
}
class Validator {
    has $.check;
    method validate($v --> True) {
        $!check.check($v);
        CATCH { when X::Bad { fail $_ } }
    }
}
my $validator = Validator.new(check => Items.new(item => Item.new));
isa-ok $validator.validate([1]), Failure, 'a method that fails in CATCH (--> True)';
ok $validator.validate(['a']), 'valid input still returns True';

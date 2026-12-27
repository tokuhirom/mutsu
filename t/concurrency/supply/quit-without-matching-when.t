use v6;
use Test;

# A QUIT whose `when` blocks do not match leaves the exception unhandled.

plan 3;

sub run-with($exception) {
    my @seen;
    my $s = Supplier.new;
    react {
        whenever $s.Supply {
            QUIT { when X::AdHoc { @seen.push: "handled" } }
        }
        start $s.quit($exception);
    }
    @seen
}

is-deeply run-with("text"), ["handled"], 'a when that matches';
class X::Other is Exception { method message { "other" } }
throws-like { run-with(X::Other.new) }, X::Other, 'one that does not';
dies-ok { react { whenever supply { die "x" } { QUIT { when Int { } } } } }, 'from a supply block';

use v6;
use Test;

# A closure may rebind a variable that was bound to a read-only parameter
# (#24345).

plan 9;

sub folded(&f, $init is raw) {
    supply {
        my $r := $init;
        whenever Supply.from-list(1 .. 3) -> \value {
            $r := f $r, value;
            emit $r;
        }
    }
}
my @got;
folded(&[+], 0).tap({ @got.push($_) });
is @got.join(' '), '1 3 6', 'in a `whenever`, from an `is raw` parameter';

sub last-only($init) {
    supply {
        my $r := $init;
        whenever Supply.from-list(1 .. 4) -> \value {
            $r := $r * value;
            LAST { emit $r }
        }
    }
}
is (await last-only(1)), 24, '... read in its LAST';

sub counter($init) { my $r := $init; -> \v { $r := $r + v } }
my &count = counter(10);
is count(1), 11, 'in a closure, from a plain parameter';
is count(2), 13, '... again';
is counter(1)(1), 2, 'each call has its own';

sub inner($init) { my $r := $init; my &c = { $r := $r + 1 }; c; c; $r }
is inner(5), 7, 'the routine sees the new binding';

sub typed($init) { my $r := $init; my &c = { $r := Int }; c; c; $r }
is typed(5).^name, 'Int', 'rebound to a type object';

sub assigned($init) { my $r := $init; my &c = { $r = 1 }; c }
dies-ok { assigned(5) }, 'an assignment still refuses the parameter';

throws-like 'sub f($a) { my &c = { $a := 5 }; c }', X::Bind::Rebind,
    'the parameter itself cannot be rebound';

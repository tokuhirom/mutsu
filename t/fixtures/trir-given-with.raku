use nqp;

# Fixture for t/vm/codegen/adr20992-trir-given-with.t: a TRIR routine runs
# `with EXPR { ... } else { ... }`, `given EXPR { ... }` and the
# statement-modifier `STMT given EXPR` (ADR-20992 B.1), the shapes of
# JSON::Fast's `jsonify`. Every routine is called at least twice.

my @log;
# A user `.defined` override is dispatched by the `with` probe, and its write
# to a captured lexical is seen by the routine afterwards.
my $probes = 0;
class Maybe {
    has $.v;
    method defined { $probes++; $!v > 0 }
    method Str { "M$!v" }
}

sub render(\x) {
    my str @out;
    my $seen = 0;
    sub classify(\obj --> Nil) {
        with obj {
            $seen = $probes;
            if nqp::istype($_, Bool) {
                nqp::push_s(@out, obj ?? "T" !! "F");
            }
            elsif nqp::istype($_, Str) {
                nqp::push_s(@out, '"');
                nqp::push_s(@out, $_);
                nqp::push_s(@out, '"');
            }
            elsif nqp::istype($_, Int) {
                nqp::push_s(@out, .Str);
            }
            elsif nqp::istype($_, Rat) {
                nqp::push_s(@out, .contains(".") ?? $_ !! "$_.0")
                  given .Str;
                # The modifier's topic is gone after it: `$_` is the Rat again.
                nqp::push_s(@out, nqp::istype($_, Rat) ?? "r" !! "?");
            }
            elsif nqp::istype($_, Maybe) {
                nqp::push_s(@out, .Str);
            }
            else {
                die "no {.^name}";
            }
        }
        else {
            nqp::push_s(@out, 'null');
        }
    }
    sub walk(\positional --> Nil) {
        for positional.list {
            classify($_);
            nqp::push_s(@out, ',');
        }
    }
    walk(x);
    nqp::push_s(@out, "|$seen");
    nqp::join('', @out)
}

# A `given` block: its `my` is its own, the topic is its value, and the
# enclosing loop's topic comes back after it.
sub scoped(\list --> Str) {
    my str @out;
    for list.list {
        given .Str {
            my $x = .chars;
            nqp::push_s(@out, "$_:$x");
        }
        nqp::push_s(@out, nqp::istype($_, Int) ?? "i" !! "s");
    }
    nqp::join(' ', @out)
}

my @docs = (1, "a", Any, True, 1.5, 2.0, Maybe.new(v => 3), Maybe.new(v => 0), Str);
for ^2 {
    say "render => ", render(@docs);
    say "scoped => ", scoped((7, "xy", 10));
    try render((1, 2e0));
    say "error => ", $!.message;
    my $f = Failure.new("boom");
    say "failure => ", render(($f,)), " handled=", $f.handled;
    say "probes => $probes";
}

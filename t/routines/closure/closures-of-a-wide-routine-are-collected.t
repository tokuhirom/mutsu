use Test;

# Closures of one activation that reach each other through its variables are
# garbage once the routine's result is dropped, however many names the routine
# has. With 32 or more they shared one table of the names the nested subs use,
# which the cycle collector took for a holder outside the cycle: every call
# stayed in memory for the rest of the program.

plan 6;

my $made      = 0;
my $destroyed = 0;
class Token {
    submethod TWEAK   { $made++ }
    submethod DESTROY { $destroyed++ }
}

enum State <Ground Escape>;

sub make-machine(:&emit!, Bool:D :$pedantic = False, Bool:D :$raw = $pedantic) {
    my $token    = Token.new;
    my $state    = Ground;
    my $type     = $raw ?? buf8 !! buf32;
    my Buf $seq  = $type.new;
    my Buf $string;
    my @actions;
    my @default;
    my sub ignore($byte) { $state = Ground; $token }
    my sub flush($byte, $new) {
        $byte.defined ?? $seq.push($byte) !! emit($byte);
        $state = $new;
    }
    my sub finish($byte) {
        $seq.push($byte);
        emit($seq.elems);
        $seq   = $type.new;
        $state = Ground;
    }
    my &finish-it := { finish($_) };
    my &flush-it  := { flush($_, Escape) };
    @default[Ground] = &flush-it;
    @default[Escape] = &finish-it;
    @actions[Escape] = [];
    @actions[Escape][7] = &ignore;
    sub step($byte) {
        $byte.defined ?? (@actions[$state][$byte] || @default[$state])($byte)
                      !! flush($byte, Ground);
    }
}

# The closures still see their own activation's variables.
{
    my @a;
    my @b;
    my &one = make-machine(emit => { @a.push($_) });
    my &two = make-machine(emit => { @b.push($_) }, :raw);
    one($_) for 1, 2, 3;
    two($_) for 9, 8, 9, 8;
    one(4);
    is @a, [2, 2], 'the first machine keeps its own state';
    is @b, [2, 2], 'and so does the second';
    one(5);
    one(7);
    one(6);
    is @a, [2, 2], 'an action found in the table resets the state';
    one(6);
    is @a, [2, 2, 3], 'and the sequence goes on';
}

{
    my $before = $destroyed;
    for ^50 { my &machine = make-machine(emit => -> $ { }) }
    $*VM.request-garbage-collection;
    ok $destroyed - $before >= 48, 'dropped machines are collected';
}
ok $destroyed <= $made, 'each one once at most';

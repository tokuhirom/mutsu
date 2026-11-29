use nqp;

# Fixture for t/vm/codegen/adr0112-trir-create-op.t: `nqp::create` in
# routines TRIR accepts, so it runs the typed `CreateO`. Each call is made
# twice (a TRIR bug gives a right first answer and a wrong later one).

class Point { has $.x = 7 }
class Built { has $.made; submethod TWEAK { $!made = 'tweaked' } }

# A codepoint store of each normalization form, filled and read back.
sub fill(\u, str $text) {
    nqp::push_i(u, nqp::ordat($text, 0));
    nqp::push_i(u, nqp::ordat($text, 1));
    u.^name ~ ':' ~ nqp::elems(u) ~ ':' ~ nqp::strfromcodes(u)
}
sub uni-forms(str $text) {
    (fill(nqp::create(Uni), $text), fill(nqp::create(NFD), $text),
     fill(nqp::create(NFC), $text), fill(nqp::create(NFKD), $text),
     fill(nqp::create(NFKC), $text)).join(' ')
}

# JSON::Fast's `parse-array` shape: a fresh IterationBuffer bound into an
# Array, then pushed onto.
sub fill-array(int $n) {
    my @result;
    nqp::bindattr(@result, List, '$!reified', my $buffer := nqp::create(IterationBuffer));
    my int $i = 0;
    while $i < $n {
        nqp::push($buffer, $i * 10);
        $i = $i + 1;
    }
    @result.join(',') ~ '/' ~ @result.elems
}

# A user class: a bare REPR allocation, no defaults, no TWEAK.
sub user-objects() {
    my $p := nqp::create(Point);
    my $b := nqp::create(Built);
    $p.^name ~ ' ' ~ ($p.x // 'undef') ~ ' ' ~ $b.^name ~ ' ' ~ ($b.made // 'undef')
}

# Two creates of the same type are distinct objects.
sub distinct() {
    my $a := nqp::create(NFD);
    my $b := nqp::create(NFD);
    nqp::push_i($a, 65);
    nqp::elems($a) ~ nqp::elems($b)
}

for ^2 {
    say 'forms => ', uni-forms('hé');
    say 'array => ', fill-array(4);
    say 'user => ', user-objects();
    say 'distinct => ', distinct();
}

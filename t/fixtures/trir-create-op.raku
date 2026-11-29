use nqp;

# Fixture for t/vm/codegen/adr0112-trir-create-op.t: `nqp::create` in
# routines TRIR accepts, so it runs the typed `CreateO`. The routines stay
# inside TRIR's shapes (no method calls); the caller inspects what they
# return. Each call is made twice (a TRIR bug gives a right first answer and
# a wrong later one).

class Point { has $.x = 7 }
class Built { has $.made; submethod TWEAK { $!made = 'tweaked' } }

# A codepoint store of each normalization form, filled and read back.
sub mk-uni(str $t) { my $u := nqp::create(Uni);  nqp::push_i($u, nqp::ordat($t, 0)); nqp::push_i($u, nqp::ordat($t, 1)); $u }
sub mk-nfd(str $t) { my $u := nqp::create(NFD);  nqp::push_i($u, nqp::ordat($t, 0)); nqp::push_i($u, nqp::ordat($t, 1)); $u }
sub mk-nfc(str $t) { my $u := nqp::create(NFC);  nqp::push_i($u, nqp::ordat($t, 0)); nqp::push_i($u, nqp::ordat($t, 1)); $u }
sub mk-nfkd(str $t) { my $u := nqp::create(NFKD); nqp::push_i($u, nqp::ordat($t, 0)); nqp::push_i($u, nqp::ordat($t, 1)); $u }
sub mk-nfkc(str $t) { my $u := nqp::create(NFKC); nqp::push_i($u, nqp::ordat($t, 0)); nqp::push_i($u, nqp::ordat($t, 1)); $u }

# JSON::Fast's `parse-array` shape: a fresh IterationBuffer bound into an
# Array, then pushed onto.
sub fill-array(int $n) {
    my @result;
    nqp::bindattr(@result, List, '$!reified', my $buffer := nqp::create(IterationBuffer));
    my int $i = 0;
    nqp::while(
      nqp::islt_i($i, $n),
      nqp::stmts(
        nqp::push($buffer, nqp::mul_i($i, 10)),
        ($i = nqp::add_i($i, 1))
      )
    );
    @result
}

# A user class: a bare REPR allocation, no defaults, no TWEAK.
sub mk-point() { nqp::create(Point) }
sub mk-built() { nqp::create(Built) }

# Two creates of the same type are distinct objects.
sub distinct() {
    my $a := nqp::create(NFD);
    my $b := nqp::create(NFD);
    nqp::push_i($a, 65);
    nqp::elems($a) ~ nqp::elems($b)
}

sub show(\u) { u.^name ~ ':' ~ nqp::elems(u) ~ ':' ~ nqp::strfromcodes(u) }

for ^2 {
    say 'forms => ', (show(mk-uni('hé')), show(mk-nfd('hé')), show(mk-nfc('hé')),
                      show(mk-nfkd('hé')), show(mk-nfkc('hé'))).join(' ');
    my @a := fill-array(4);
    say 'array => ', @a.join(','), '/', @a.elems;
    my $p := mk-point;
    my $b := mk-built;
    say 'user => ', $p.^name, ' ', ($p.x // 'undef'), ' ', $b.^name, ' ', ($b.made // 'undef');
    say 'distinct => ', distinct();
}

use nqp;

# Fixture for t/vm/codegen/adr20992-trir-encoder-nqp-ops.t: the typed TRIR
# forms of the `nqp::` ops a type-dispatching encoder runs per value
# (ADR-20992 Part A): `istype` against a type, `isconcrete`, `decont`, `atpos`
# and `push_s`. Every routine is called twice (a TRIR bug gives a right first
# answer and a wrong later one), and each covers the operands the typed form
# hands on to the generic op as well as the ones it answers itself.

class Point { has $.x }
class Point3D is Point { has $.z }
role Named { }
class Tag does Named { }
subset Small of Int where * < 10;

# The encoder's loop: one routine writes every element of a list into a str
# array, dispatching on the element's type.
sub encode-all(\list, \out --> Nil) {
    my $reified := nqp::getattr(list, List, '$!reified');
    my int $i = -1;
    my int $n = nqp::elems($reified);
    nqp::while(
      nqp::islt_i(($i = nqp::add_i($i, 1)), $n),
      nqp::stmts(
        (my $v := nqp::decont(nqp::atpos($reified, $i))),
        nqp::if(
          nqp::isconcrete($v),
          nqp::if(
            nqp::istype($v, Bool),
            nqp::push_s(out, nqp::if($v, 'true', 'false')),
            nqp::if(
              nqp::istype($v, Str),
              nqp::stmts(nqp::push_s(out, '"'), nqp::push_s(out, $v), nqp::push_s(out, '"')),
              nqp::if(
                nqp::istype($v, Int),
                nqp::push_s(out, $v.Str),
                nqp::push_s(out, 'other')))),
          nqp::push_s(out, 'null')),
        nqp::push_s(out, ',')));
}

sub encode(\list) {
    my str @out;
    encode-all(list, @out);
    @out.join
}

# `istype` against built-in, user, inherited, role and subset types, with
# built-in values, instances, type objects and a container.
sub types(\a, \b) {
    my $obj := Point3D.new(x => 1, z => 2);
    join ' ', nqp::istype(a, Int), nqp::istype(a, Cool), nqp::istype(a, Str),
      nqp::istype(b, Int), nqp::istype($obj, Point), nqp::istype($obj, Point3D),
      nqp::istype($obj, Named), nqp::istype(Tag.new, Named), nqp::istype(Point, Point),
      nqp::istype(a, Small), nqp::istype(b, Small), nqp::istype(Any, Int),
      nqp::istype(Int, Int), nqp::istype(Nil, Mu)
}

# `istype` whose type operand is not a constant keeps the generic op.
sub dynamic-type(\v, \t) { nqp::istype(v, t) }

# `isconcrete` and `decont` of every kind of operand.
sub concrete(\a) {
    my $list := nqp::list(a, Int, Nil, Point.new(x => 1), Point);
    join ' ', nqp::isconcrete(nqp::atpos($list, 0)), nqp::isconcrete(nqp::atpos($list, 1)),
      nqp::isconcrete(nqp::atpos($list, 2)), nqp::isconcrete(nqp::atpos($list, 3)),
      nqp::isconcrete(nqp::atpos($list, 4)), nqp::isconcrete(a)
}

# `atpos` on an Array's `$!reified`, whose slots are the elements'
# containers: an assignment through one writes the Array.
sub through-reified(\arr) {
    my $reified := nqp::getattr(arr, List, '$!reified');
    my $cell := nqp::atpos($reified, 1);
    $cell = 'changed';
    nqp::decont(nqp::atpos($reified, 0)) ~ ' ' ~ nqp::isconcrete(nqp::atpos($reified, 9))
}

# `atpos` on a raw list: negative and past-the-end indices, a boxed index,
# and a high-level List, which the REPR check refuses.
sub positions() {
    my $list := nqp::list('a', 'b', 'c');
    my $boxed = 1;
    my $high := (1, 2, 3);
    my $refused = 'ok';
    try { nqp::atpos($high, 0); CATCH { default { $refused = .message } } }
    join ' ', nqp::atpos($list, -1), nqp::atpos($list, 0), nqp::atpos($list, $boxed),
      nqp::isconcrete(nqp::atpos($list, 7)), $refused
}

# `push_s` onto a str array (a Str, a native int, a numeric literal) and onto
# a raw `list_s`, which the typed form hands on; then a non-string value.
sub pushes(int $n) {
    my str @out;
    my $raw := nqp::list_s();
    nqp::push_s(@out, 'a');
    nqp::push_s(@out, $n);
    nqp::push_s(@out, 42);
    my $pushed := nqp::push_s($raw, 'x');
    nqp::push_s($raw, 'y');
    my $err = 'ok';
    try { nqp::push_s(@out, Point.new(x => 1)); CATCH { default { $err = .message } } }
    join ' ', @out.join(','), nqp::elems($raw), $pushed, $err
}

for ^2 {
    say 'encode => ', encode((1, 'a', True, Any, 2.5, False, -7, '').List);
    say 'encode-array => ', encode([3, 'b', Str]);
    say 'types => ', types(5, 'x');
    say 'dynamic-type => ', dynamic-type(5, Int), ' ', dynamic-type('x', Int);
    say 'concrete => ', concrete(3);
    say 'through-reified => ', through-reified(my @a = 1, 2), ' ', @a.join(',');
    say 'positions => ', positions();
    say 'pushes => ', pushes(7);
}

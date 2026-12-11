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

# `istype` against built-in, user, inherited, role and subset types, with
# built-in values, instances, type objects and an Array element's container.
sub types(\a, \b, \obj, \tag, \arr) {
    my $reified := nqp::getattr(arr, List, '$!reified');
    join ' ', nqp::istype(a, Int), nqp::istype(a, Cool), nqp::istype(a, Str),
      nqp::istype(b, Int), nqp::istype(obj, Point), nqp::istype(obj, Point3D),
      nqp::istype(obj, Named), nqp::istype(tag, Named), nqp::istype(Point, Point),
      nqp::istype(a, Small), nqp::istype(b, Small), nqp::istype(Any, Int),
      nqp::istype(Int, Int), nqp::istype(nqp::atpos($reified, 0), Int),
      nqp::istype(nqp::atpos($reified, 1), Int)
}

# `istype` whose type operand is not a constant keeps the generic op.
sub dynamic-type(\v, \t) { nqp::istype(v, t) }

# `isconcrete` and `decont` of every kind of operand: a value, a type object,
# an instance, and an Array's element containers through its `$!reified`.
sub concrete(\a, \obj, \arr) {
    my $list := nqp::list(a, Int, obj, Point);
    my $reified := nqp::getattr(arr, List, '$!reified');
    join ' ', nqp::isconcrete(nqp::atpos($list, 0)), nqp::isconcrete(nqp::atpos($list, 1)),
      nqp::isconcrete(nqp::atpos($list, 2)), nqp::isconcrete(nqp::atpos($list, 3)),
      nqp::isconcrete(a), nqp::isconcrete(nqp::atpos($reified, 0)),
      nqp::isconcrete(nqp::decont(nqp::atpos($reified, 1))), nqp::decont(nqp::atpos($reified, 0)),
      nqp::isconcrete(nqp::atpos($reified, 9))
}

# `atpos` on a raw list: negative and past-the-end indices and a boxed index.
sub positions(\boxed) {
    my $list := nqp::list('a', 'b', 'c');
    join ' ', nqp::atpos($list, -1), nqp::atpos($list, 0), nqp::atpos($list, boxed),
      nqp::isconcrete(nqp::atpos($list, 7))
}

# `atpos` on a high-level List, which the REPR check refuses.
sub refused-atpos(\high) { nqp::atpos(high, 0) }

# `push_s` onto a str array (a Str, a boxed Str, a numeric literal) and onto
# a raw `list_s`, which the typed form hands on.
sub pushes(\out, \s) {
    my $raw := nqp::list_s();
    nqp::push_s(out, 'a');
    nqp::push_s(out, s);
    nqp::push_s(out, 42);
    my $pushed := nqp::push_s($raw, 'x');
    nqp::push_s($raw, 'y');
    nqp::elems($raw) ~ ' ' ~ $pushed
}

# `push_s` of a value that is not a string.
sub push-other(\out, \v) { nqp::push_s(out, v) }

my $point3d := Point3D.new(x => 1, z => 2);
my $tag := Tag.new;
my $point := Point.new(x => 1);
for ^2 {
    my str @a;
    my $out := @a;
    my $list := (1, 'a', True, Any, 2.5, False, -7, '').List;
    encode-all($list, $out);
    say 'encode => ', @a.join;
    my str @b;
    my $out-b := @b;
    my $array := [3, 'b', Str];
    encode-all($array, $out-b);
    say 'encode-array => ', @b.join;
    my $elems := [4, Int];
    say 'types => ', types(5, 'x', $point3d, $tag, $elems);
    say 'dynamic-type => ', dynamic-type(5, Int), ' ', dynamic-type('x', Int);
    say 'concrete => ', concrete(3, $point, $elems);
    say 'positions => ', positions(1);
    my $high := (1, 2, 3);
    my $refused = 'ok';
    try { refused-atpos($high); CATCH { default { $refused = .message } } }
    say 'refused-atpos => ', $refused;
    my str @c;
    my $out-c := @c;
    say 'pushes => ', pushes($out-c, 'b'), ' ', @c.join(',');
    my $err = 'ok';
    try { push-other($out-c, $point); CATCH { default { $err = 'died' } } }
    say 'push-other => ', $err;
}

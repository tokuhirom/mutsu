use Test;

# An `is Array` subclass inherits Array's element producers, so `.values`,
# `.kv`, `.pairs`, `.reverse`, `.sort` and `.Seq` hand out the elements' own
# Scalar containers, exactly as for a plain Array (#19736, PDF's
# `PDF::COS::Tie!tie-container`).

plan 11;

class B is Array { }

{
    my $b = B.new(1, 2, 3);
    $_++ for $b.values;
    is-deeply $b.List, (2, 3, 4), '.values aliases the elements';
    $_++ for $b.reverse;
    is-deeply $b.List, (3, 4, 5), '.reverse aliases the elements';
    $_++ for $b.sort;
    is-deeply $b.List, (4, 5, 6), '.sort aliases the elements';
    for $b.kv -> $k, $v is rw { $v++ }
    is-deeply $b.List, (5, 6, 7), '.kv value slots alias the elements';
    .value++ for $b.pairs;
    is-deeply $b.List, (6, 7, 8), '.pairs values alias the elements';
    $_++ for $b.Seq;
    is-deeply $b.List, (7, 8, 9), '.Seq aliases the elements';
    my $m = 'values';
    $_++ for $b."$m"();
    is-deeply $b.List, (8, 9, 10), 'a runtime method name aliases too';
}

class Att { has &.coerce = -> $lval is rw, Mu $type { $lval = $lval ~ '!' } }
my $att = Att.new;
my &coerce = $att.coerce;

sub tie-container($lval is raw) {
    my \v = $lval.values;
    for v {
        unless $_ ~~ Int {
            ($att.coerce)($_, Str);
        }
    }
    $lval
}

# At the top level, as in the PDF reduction: the loop's `$b` is a plain
# lexical, not a block-scoped one.
my $pb = B.new;
$pb[$_] = <a b>[$_] for ^2;
for $pb.values { coerce($_, Str) }
is-deeply $pb.List, <a! b!>, 'an `is rw` pointy parameter binds a .values element';
lives-ok { tie-container($pb) }, 'a sigilless-bound .values Seq keeps its containers';
is-deeply $pb.List, <a!! b!!>, '... and the write reaches the element';

# The direct reduction of the PDF failure: binding the element to the `is rw`
# parameter died with "expects a writable container".
my &c = -> $lval is rw, Mu $t { $lval = $lval ~ '?' };
sub tc($lval is raw) {
    my \v = $lval.values;
    for v { c($_, Str) }
    $lval
}
lives-ok { tc($pb) }, 'an `is rw` parameter binds a sigilless .values element';

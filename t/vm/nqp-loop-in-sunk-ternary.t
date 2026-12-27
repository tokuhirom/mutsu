use v6;
use nqp;
use Test;

plan 7;

# `COND ?? nqp::while(...) !! nqp::while(...)` written as a statement runs the
# loop it chooses, as CBOR::Simple decodes a typed array.
sub filled($up, $n) {
    my $array := array[int64].new;
    nqp::setelems($array, $n);
    my int $i = -1;
    $up
    ?? nqp::while(nqp::islt_i(($i = nqp::add_i($i, 1)), $n), nqp::bindpos_i($array, $i, $i))
    !! nqp::while(nqp::islt_i(($i = nqp::add_i($i, 1)), $n), nqp::bindpos_i($array, $i, 7));
    $array
}
is filled(True, 3).join(','), '0,1,2', 'the first loop of a choice runs';
is filled(False, 3).join(','), '7,7,7', 'the second loop of a choice runs';

sub counted(&run) {
    my @seen;
    run(@seen);
    @seen.join(',')
}
my $yes = 1;
is counted(-> @seen {
    my int $i = 0;
    $yes ?? nqp::until(nqp::isge_i($i, 2), nqp::stmts(@seen.push($i), ($i = nqp::add_i($i, 1)))) !! 0;
    Nil
}), '0,1', 'nqp::until';
is counted(-> @seen {
    my int $i = 0;
    $yes ?? nqp::repeat_while(nqp::islt_i($i, 2), nqp::stmts(@seen.push($i), ($i = nqp::add_i($i, 1)))) !! 0;
    Nil
}), '0,1', 'nqp::repeat_while';
is counted(-> @seen {
    my int $i = 0;
    $yes ?? (0 ?? 1 !! nqp::while(nqp::islt_i($i, 2), nqp::stmts(@seen.push($i), ($i = nqp::add_i($i, 1))))) !! 0;
    Nil
}), '0,1', 'a loop in a choice in a choice';
is counted(-> @seen {
    my int $i = 0;
    $yes ?? nqp::if($yes, nqp::while(nqp::islt_i($i, 2), nqp::stmts(@seen.push($i), ($i = nqp::add_i($i, 1))))) !! 0;
    Nil
}), '0,1', 'a loop in an nqp::if in a choice';
is counted(-> @seen {
    $yes ?? (gather { @seen.push('ran') }) !! 0;
    Nil
}), '', 'any other choice is dropped without being sunk';

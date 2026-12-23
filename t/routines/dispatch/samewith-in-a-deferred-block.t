use Test;

# `samewith` in a block means the routine the block was written in, also when
# the block runs after that routine returned (#23373).
plan 5;

proto g($p, $t) {*}
multi g(@p, $t) {
    @p.map: -> $x {
        if $x eqv $t { $x }
        elsif $x ~~ List { $_ with samewith $x, $t }
    } andthen .head
}
is g((1, (2, (3, 4))), 4), 4, 'a pointy block handed to .map';

multi f(Int $n) { $n > 2 ?? "end$n" !! { samewith $n + 1 } }
my $c = f(1);
is $c().(), "end3", 'a returned block';

class D { multi method m(Int $n) { $n > 1 ?? "m$n" !! -> { samewith $n + 1 } } }
is D.new.m(1).(), "m2", 'a method';

my &h = sub ($x) { $x ~~ List ?? $x.map({ samewith $_ }).List !! $x + 1 };
is-deeply h((1, (2, 3))), (2, (3, 4)), 'an anonymous sub';
is (1, (2, 3)).&h.raku, (2, (3, 4)).raku, 'called as a method';

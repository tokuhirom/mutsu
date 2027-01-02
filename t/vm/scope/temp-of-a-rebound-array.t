use Test;

# `temp` and `let` of an array or hash that was bound with `:=`, in a closure.

plan 9;

our Str @v;

sub f { my @v; @v := [64]; (1,).map({ { temp @v = 75, 1; }; @v.raku }).join }
is f(), '[64]', 'temp in a map block';
sub g { my @v; @v := [64]; my &c = { { temp @v; @v = 75, 1; }; @v.raku }; c() }
is g(), '[64]', 'a temp without an assignment, in a closure';
sub h { my %h; %h := { a => 1 }; (1,).map({ { temp %h = b => 2; }; %h.raku }).join }
is h(), '{:a(1)}', 'a hash';
sub l { my @v; @v := [64]; (1,).map({ { let @v = 75, 1; Nil }; @v.raku }).join }
is l(), '[64]', 'let of a block that fails';
sub both {
    my @v; @v := [92, 93];
    sub i { { temp @v = 96, 1; }; @v.raku }
    i() ~ (1,).map({ { temp @v = 13, 1; }; @v.raku }).join
}
is both(), '[92, 93][92, 93]', 'beside an our array of the name';
{
    my @v; @v := my @w = 1, 2;
    my &c = { { temp @v = 75, 1; is @w.raku, '[75, 1]', 'the other name sees the temporary' }; @v.push: 3 };
    c();
    is-deeply @w, [1, 2, 3], 'and is still bound afterwards';
    my &r = { @v := [9]; { temp @v = 8; }; @v.raku };
    is r(), '[9]', 'a bind in the closure';
    is @v.raku ~ @w.raku, '[9][1, 2, 3]', 'the outer variable has the new one';
}

use Test;
# `:$x is raw` and `*%a` given a read-only parameter, a variable, a value or nothing (#15688).
class C {
    has $.kept is rw;
    method raw-read(:$x is raw) { $x }
    method raw-assign(:$x is raw) { $x = 9; $x }
    method raw-inc(:$x is raw) { $x++; $x }
    method raw-op(:$x is raw) { $x += 5; $x }
    method raw-meta(:$x is raw) { $x .= succ; $x }
    method raw-in-block(:$x is raw) { my &b = { $x = 7 }; b(); $x }
    method raw-relay(:$x is raw) { self.raw-assign(:$x) }
    method raw-relay-rw(:$x is raw) { self.rw-take($x) }
    method rw-take($y is rw) { $y = 3; $y }
    method raw-same(:$x is raw, :$y is raw) { $x =:= $y }
    method raw-list(:$x is raw) { ($x, 2).map({ $_ + 1 }).join(',') }
    method pos-assign($x is raw) { $x = 9; $x }
    method term-assign(\x) { x = 9; x }
    method slurpy-read(*%a) { %a<x> }
    method slurpy-assign(*%a) { %a<x> = 9; %a<x> }
    method slurpy-bind(*%a) { my $z := %a<x>; $z = 9; $z }
    method slurpy-delete(*%a) { %a<x>:delete; %a.elems }
    method slurpy-new(*%a) { %a<n> = 1; %a<n> + %a<x> }
    method slurpy-copy(*%a) { my %b = %a; %b<x> = 8; "%a<x> %b<x>" }
    method slurpy-keep(*%a) { $!kept := %a<x>; $!kept }
    method slurpy-map(*%a) { $_ = $_ + 1 for %a.values; %a<x> }
    method times(:$x is raw) { my $n = 0; $n++ for $x; $n }
    method times-of(*%a) { my $n = 0; $n++ for %a<x>; $n }
    method flat-of(:$x is raw) { my @l = |$x; @l.elems }
    method var-of(:$x is raw) { $x.VAR.^name }
    method var-of-elem(*%a) { %a<x>.VAR.^name }
    method keep-raw(:$x is raw) { $!kept := $x; $!kept }
    method set-kept(:$x is raw) { $!kept := $x; $!kept = 8 }
    method closure(:$x is raw) { -> { $x } }
    method push-it(:$x is raw) { $x.push(5); $x.elems }
    method nominal(Int :$x is raw) { $x + 1 }
    method with-default(:$x is raw = 5) { $x }
    method both(:$x is raw, *%r) { $x + %r<y> }
}
sub readonly($v) {
    my $c = C.new;
    for ^3 {
        is $c.raw-read(:x($v)), 3, 'read';
        dies-ok { $c.raw-assign(:x($v)) }, 'assign dies';
        dies-ok { $c.raw-inc(:x($v)) }, '++ dies';
        dies-ok { $c.raw-op(:x($v)) }, '+= dies';
        dies-ok { $c.raw-meta(:x($v)) }, '.= dies';
        dies-ok { $c.raw-in-block(:x($v)) }, 'assign in a block dies';
        dies-ok { $c.raw-relay(:x($v)) }, 'assign after a relay dies';
        dies-ok { $c.raw-relay-rw(:x($v)) }, 'relay to is rw dies';
        dies-ok { $c.pos-assign($v) }, 'positional assign dies';
        dies-ok { $c.term-assign($v) }, 'sigilless assign dies';
        is $c.raw-list(:x($v)), '4,3', 'in a list';
        is $c.slurpy-read(:x($v)), 3, 'slurpy read';
        dies-ok { $c.slurpy-assign(:x($v)) }, 'slurpy element assign dies';
        dies-ok { $c.slurpy-bind(:x($v)) }, 'assign through a bound slurpy element dies';
        is $c.slurpy-delete(:x($v), :y($v)), 1, 'slurpy delete';
        is $c.slurpy-new(:x($v)), 4, 'new slurpy element';
        is $c.slurpy-copy(:x($v)), '3 8', 'a copy of the slurpy is writable';
        is $c.slurpy-keep(:x($v)), 3, 'attribute bound to a slurpy element';
        dies-ok { $c.slurpy-map(:x($v)) }, 'assigning the values dies';
        is $c.nominal(:x($v)), 4, 'typed';
        dies-ok { $c.nominal(:x("$v x")) }, 'type is checked';
        is $c.with-default(:x($v)), 3, 'default not used';
        is $c.with-default, 5, 'default used';
        is $c.both(:x($v), :y($v)), 6, 'both';
        is $v, 3, 'unchanged';
    }
}
readonly(3);
sub arr($v) { my $c = C.new; is $c.push-it(:x($v)), $_ + 3, "push to a scalar holding an array $_" for ^3 }
arr([1, 2]);
sub arr2(@v) { my $c = C.new; is $c.push-it(:x(@v)), $_ + 3, "push to an array parameter $_" for ^3; }
{ my @a = 1, 2; arr2(@a); is @a.elems, 5, 'the caller sees the pushes' }
sub writable($v is copy) {
    my $c = C.new;
    for ^3 {
        $v = 3;
        is $c.raw-assign(:x($v)), 9, 'copy: assign'; is $v, 9, 'seen';
        $v = 3; is $c.slurpy-assign(:x($v)), 9, 'copy: slurpy assign'; is $v, 9, 'seen';
    }
}
writable(3);
sub message($v) { my $c = C.new; my @m; for ^3 { try $c.raw-assign(:x($v)); @m.push: $!.^name; try $c.slurpy-assign(:x($v)); @m.push: $!.^name; try $c.raw-inc(:x($v)); @m.push: $!.^name }; @m.unique.join(' ') }
is message(3), 'X::AdHoc X::Multi::NoMatch', 'exception types';
sub items($v) {
    my $c = C.new;
    for ^3 {
        is $c.times(:x($v)), 1, 'an itemized list is one item';
        is $c.times-of(:x($v)), 1, 'and as a slurpy element';
        is $c.flat-of(:x($v)), 2, 'slips';
    }
}
items([1, 2]); items((1, 2)); items($(1, 2));
sub reflect($v) {
    my $c = C.new;
    for ^3 {
        is $c.var-of(:x($v)), $v.VAR.^name, '.VAR';
        is $c.var-of-elem(:x($v)), $v.VAR.^name, '.VAR of the element';
        is $c.keep-raw(:x($v)), 3, 'attribute bound';
        dies-ok { $c.set-kept(:x($v)) }, 'assigning the bound attribute dies';
        is $c.closure(:x($v))(), 3, 'closure';
    }
}
reflect(3);
class D {
    has $.a = 5;
    method opt(:$x is raw) { $x.defined ?? $x !! 'none' }
    method opt-assign(:$x is raw) { $x = 1; $x }
    method def(:$x is raw = self.a) { $x }
    method def-assign(:$x is raw = self.a) { $x = 1; $x }
    method typed(Int :$x is raw) { $x // 'none' }
    method mu(Mu :$x is raw, Bool :$y) { $y ?? $x.raku !! 'no' }
    method two(:$x is raw, :$y is raw) { ($x, $y) = ($y, $x); 1 }
    method req(:$x! is raw) { $x }
    method calls(:$x is raw) { $x = $x + 1; self.opt(:$x) }
    method blocks(:$x is raw) { for ^2 { $x = $x + 1 }; $x }
    method next-one(:$x is raw) { $x }
}
class E is D { method next-one(:$x is raw) { $x = 2; callsame } }
{
    my $d = D.new;
    for ^4 {
        my $v = 3; my Int $i = 4; my @l = 1, 2; my %h = k => 6; my $w = 7;
        is $d.opt(:x($v)), 3, 'a variable';
        is $d.opt, 'none', 'omitted';
        is $d.opt(:x(9)), 9, 'a value';
        is $d.opt-assign(:x($v)), 1, 'assigned'; is $v, 1, 'the variable sees it';
        dies-ok { $d.opt-assign(:x(9)) }, 'a value cannot be assigned';
        dies-ok { $d.opt-assign }, 'nor an omitted one';
        is $d.def, 5, 'default'; is $d.def(:x($v)), 1, 'default not used';
        dies-ok { $d.def-assign }, 'the default value cannot be assigned';
        is $d.typed(:x($i)), 4, 'typed'; is $d.typed, 'none', 'typed, omitted';
        dies-ok { $d.typed(:x('s')) }, 'type checked';
        dies-ok { $d.opt-assign(:x($i)); $i = 's' }, 'the constraint of the variable stays';
        is $d.mu(:x(Mu), :y), 'Mu', 'Mu takes Mu';
        dies-ok { $d.opt(:x(Mu)) }, 'an untyped one does not';
        $v = 1; $d.two(:x($v), :y($w)); is "$v $w", '7 1', 'swapped';
        dies-ok { $d.req }, 'required'; is $d.req(:x($v)), 7, 'required, given';
        is $d.calls(:x($v)), 8, 'passed on'; is $v, 8, 'seen';
        is $d.blocks(:x($v)), 10, 'in a loop'; is $v, 10, 'seen';
        $d.opt-assign(:x(@l[0])); is @l[0], 1, 'an element';
        $d.opt-assign(:x(%h<k>)); is %h<k>, 1, 'a hash element';
        is $d.opt(:x(@l)).elems, 2, 'an array';
        is E.new.next-one(:x($v)), 2, 'callsame'; is $v, 2, 'seen';
        is $d.opt(:x(1), :x($v)), 2, 'the last one wins';
    }
}
sub many($d, $v is copy) { for ^3 { $d.opt-assign(:x($v)); is $v, 1, 'a copy parameter'; $v = 4 } }
many(D.new, 3);
done-testing;

use v6;
use Test;

# `$.attr` is `$(self.attr)`, an item with a container of its own, so it binds
# an `is rw` parameter even when the accessor is read-only; and a container
# taken from an attribute refuses a value in the attribute's name (#23360).

plan 17;

sub pos-rw($x is rw)     { $x = 9; $x }
sub named-rw(:$x! is rw) { $x = 9; $x }

class C {
    has $.ro = 1;
    has Int $.typed is rw = 1;
    has Int $!private = 2;
    has $.checked is rw where * > 0 = 1;

    method five { 5 }
    method take($x is rw) { $x = 9; $x }

    method positional { pos-rw($.ro) }
    method named      { named-rw(x => $.ro) }
    method parens     { pos-rw(($.ro)) }
    method to-method  { self.take($.ro) }
    method computed   { named-rw(x => $.five) }
    method bare-call  { named-rw(x => self.ro) }

    method bind-private { my $r := $!private; $r = "s" }
    method rw-private   { my sub w($x is rw) { $x = "s" }; w($!private) }
    method rw-accessor  { my sub w($x is rw) { $x = "s" }; w(self.typed) }
}

is C.new.positional, 9, 'a read-only `$.attr` as a positional rw argument';
is C.new.named, 9, '... as a named one';
is C.new.parens, 9, '... in parentheses';
is C.new.to-method, 9, '... to a method';
is C.new.computed, 9, 'a method that is no accessor';
dies-ok { C.new.bare-call }, '`self.attr` hands over the value alone';
{ my $c = C.new; $c.named; is $c.ro, 1, 'the attribute is not written' }

sub message(&code) { try code(); $!.message }
is message({ C.new.bind-private }),
    'Type check failed in assignment to $!private; expected Int but got Str ("s")', 'a bound attribute';
is message({ C.new.rw-private }),
    'Type check failed in assignment to $!private; expected Int but got Str ("s")', 'an attribute argument';
is message({ C.new.rw-accessor }),
    'Type check failed in assignment to $!typed; expected Int but got Str ("s")', 'an accessor argument';
is message({ my $r := C.new.typed; $r = "s" }),
    'Type check failed in assignment to $!typed; expected Int but got Str ("s")', 'a bound accessor';

{
    my $c = C.new;
    my $r := $c.checked;
    is message({ $r = -1 }),
        'Type check failed in assignment to $!checked; expected <anon> but got Int (-1)', 'the `where` clause holds for a bound accessor';
    is $c.checked, 1, '... and the value is kept';
    $r = 5;
    is $c.checked, 5, '... while a good value is stored';
}

{
    my class Rw { has $.a is rw = 1 }
    my $c = Rw.new;
    { my sub w($x is rw) { $x = 5 }; w($c.a) }
    is $c.a, 5, 'an accessor argument of a sub declared in a block';
    sub outer { my sub w($x is rw) { $x = 6 }; w($c.a) }
    outer;
    is $c.a, 6, '... in a routine';
    sub outer-named { my sub w(:$x! is rw) { $x = 7 }; w(x => $c.a) }
    outer-named;
    is $c.a, 7, '... as a named argument';
}

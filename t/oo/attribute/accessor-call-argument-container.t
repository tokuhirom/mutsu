use v6;
use Test;

# An attribute handed to a call is its container wherever the parameter keeps
# one: `x => $!a` for a `*%o` parameter, `$.a` for an `is rw` one (#23305).

plan 20;

sub store(*%o)          { %o<x> = 7; %o<x> }
sub keep(*%o)           { %o }
sub forward(*%o)        { named-rw(|%o) }
sub named-rw(:$x! is rw) { $x = 12 }
sub pos-rw($x is rw)    { $x = 9; $x }
sub pos-raw($x is raw)  { $x = 10 }
sub pos-copy($x is copy) { $x = 11 }

class C {
    has $.a is rw = 1;
    has $.ro = 1;
    has $!u;
    has Int $!t = 2;
    has $.list = [1, 2];

    method slurped            { store(x => $!a); $!a }
    method slurped-colon      { store(:x($!a)); $!a }
    method slurped-undefined  { store(x => $!u); $!u }
    method slurped-forwarded  { forward(x => $!a); $!a }
    method slurped-kept       { my %h := keep(x => $!a); $!a = 20; %h<x> }
    method slurped-copied     { my %h = keep(x => $!a); %h<x> = 22; $!a }
    method slurped-typed      { try { my %h := keep(x => $!t); %h<x> = "s" }; $!t }
    method slurped-accessor   { store(x => $.a); $!a }
    method slurped-method     { self.take(x => $!a); $!a }
    method take(*%o)          { %o<x> = 4 }
    method beside-bare        { my $r = try store(:$!u, x => 1); $r // "refused" }

    method positional         { pos-rw($.a); $!a }
    method positional-raw     { pos-raw($.a); $!a }
    method positional-copy    { pos-copy($.a); $!a }
    method positional-parens  { pos-rw(($.a)); $!a }
    method positional-method  { self.write($.a); $!a }
    method write($x is rw)    { $x = 6 }
    method positional-closure { my &c = -> $x is rw { $x = 5 }; c($.a); $!a }
    method named              { named-rw(x => $.a); $!a }
    method read-only          { pos-rw($.ro) ~ $!ro }
    method item               { flat(0, $.list).elems }
}

is C.new.slurped, 7, 'a slurpy hash element of `x => $!a` writes the attribute';
is C.new.slurped-colon, 7, 'so does `:x($!a)`';
is C.new.slurped-undefined, 7, 'an attribute without a value too';
is C.new.slurped-forwarded, 12, 'the container passes through `|%o`';
is C.new.slurped-kept, 20, 'a kept slurpy hash sees a later write of the attribute';
is C.new.slurped-copied, 1, 'a hash the slurpy is assigned to does not write back';
is C.new.slurped-typed, 2, 'the attribute type refuses a wrong value';
is C.new.slurped-accessor, 7, '`x => $.a` hands out an rw attribute';
is C.new.slurped-method, 4, 'a method takes the container as a sub does';
is C.new.beside-bare, 'refused', 'a bare value beside an attribute stays immutable';

is C.new.positional, 9, '`$.a` binds an `is rw` parameter';
is C.new.positional-raw, 10, '... an `is raw` one';
is C.new.positional-copy, 1, '... and is copied for `is copy`';
is C.new.positional-parens, 9, 'parentheses do not change that';
is C.new.positional-method, 6, 'a method parameter binds it';
is C.new.positional-closure, 5, 'a pointy block parameter binds it';
is C.new.named, 12, 'a named parameter binds it';
is C.new.read-only, '91', 'a read-only accessor lends a container of its own';
is C.new.item, 2, '`$.list` is still one item of a list';
is C.new.list.elems, 2, 'and the accessor itself is unchanged';

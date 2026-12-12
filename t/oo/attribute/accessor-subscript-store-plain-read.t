use Test;

# `$obj.attr{$k} = $v` / `$obj.attr[$i] = $v` through a generated accessor
# reads the attribute directly; an accessor a class overrides, wraps or
# inherits still decides what the store reaches.

plan 11;

role Node { }
class N does Node { }

class T {
    has %.h;
    has Node %.typed;
    has @.a;
}

my $t = T.new;
for ^20 {
    $t.h{"k$_"} = $_;
    $t.a[$_] = $_ * 2;
    $t.typed{"n$_"} = N.new;
}
is $t.h.elems, 20, 'hash stores through the accessor land in the attribute';
is $t.a[19], 38, 'array stores through the accessor land in the attribute';
is $t.typed.elems, 20, 'typed hash stores land in the attribute';
throws-like { $t.typed<bad> = 42 }, X::TypeCheck::Assignment,
    message => /'%!typed'/, 'a typed hash still checks the stored element';

class Sub is T { }
my $s = Sub.new;
$s.h<x> = 1;
is $s.h<x>, 1, 'an inherited accessor stores into the instance';

class Over {
    has %!store;
    has %.h;
    method h { %!store }
}
my $o = Over.new;
$o.h<k> = 'v';
is $o.h<k>, 'v', 'a user accessor decides the container the store reaches';
is $o.h.elems, 1, 'the user accessor container holds the element';

class Wrapped { has %.h }
my $calls = 0;
Wrapped.^find_method('h').wrap(-> |c { $calls++; callsame });
my $w = Wrapped.new;
$w.h<a> = 1;
ok $calls >= 1, 'a wrapped accessor runs its wrapper on the store';
is $w.h<a>, 1, 'the wrapped accessor store lands';

my @objs = T.new xx 3;
.h<shared> = 1 for @objs;
is @objs.map(*.h<shared>).sum, 3, 'a topic invocant stores into each object';
is T.new.h.elems, 0, 'a fresh instance starts with an empty hash';

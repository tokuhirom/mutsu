use Test;

# A method that a compiled (type-specialized) body runs stores into its own
# `is copy` parameters, refills an array parameter from a slip, takes a type
# name as a parameter's default and passes its variables on by name. Every
# method here is called often enough to be specialized.

plan 35;

constant N = 600;

class Plain {
    has $.inner;
    method one { 1 }

    method scalar(:$x is copy, Bool:D :fb(:$flag) is copy = False) {
        $x = $x + self.one;
        $flag = True if $x > 3;
        "$x $flag"
    }
    method reset(:$x is copy = 7, :$nil) {
        $x = $x + self.one;
        $x = Nil if $nil;
        $x
    }
    method typed(Int :$x is copy = 1, :$v) {
        $x = $v;
        $x + self.one
    }
    method captured(:$x is copy, :@a is copy) {
        $x = $x + self.one;
        @a = |%(:k[8, 9, $x])<k>;
        my $read = { "$x @a[]" };
        $x = $x + 1;
        $read() ~ ' ' ~ EVAL('"$x @a[]"')
    }
    method slip(:@p is copy) {
        my %h = :@p;
        my $before = @p.WHICH;
        @p = |%h<p>;
        my $same = $before eqv @p.WHICH;
        %(:@p, :$same)
    }
    method slip-from(:@p is copy, :%from) {
        @p = |%from<p>;
        @p
    }
    method slip-loop(:@p is copy, :%from) {
        my $sum = 0;
        for @p -> $e { @p = |%from<p>; $sum = $sum + $e }
        "$sum @p[]"
    }
    method single(:$x) {
        my %h = :$x;
        %h<x> = %h<x> + self.one;
        "%h<x> $x"
    }
    method given-attr { if $.inner { 'yes' } else { 'no' } }
}

sub last-of(&code) { my $r; $r = code() for ^N; $r }

my $o = Plain.new;
is last-of({ $o.scalar(:x(1)) }), '2 False', 'a store into a copied scalar parameter';
is last-of({ $o.scalar(:x(5)) }), '6 True', '... and into an aliased one with a default';
my $mine = 5;
is last-of({ $o.scalar(:x($mine)) }), '6 True', '... given a variable';
is $mine, 5, '... which keeps its value';
is last-of({ $o.reset }), 8, 'the default is taken again on every call';
is-deeply last-of({ $o.reset(:nil) }), Any, 'Nil stored into a copied parameter';
is last-of({ $o.typed(:v(4)) }), 5, 'a typed copied parameter';
throws-like { $o.typed(:v<abc>) }, X::TypeCheck::Assignment, '... refuses another type';
is last-of({ $o.typed(:v(6)) }), 7, '... and works afterwards';
is last-of({ $o.captured(:x(1), :a[1, 2]) }), '3 8 9 2 3 8 9 2',
    'a closure and EVAL after the stores see the parameters';

my @given = 1, 2, 3;
is-deeply last-of({ $o.slip(:p(@given)) }), %(:p[1, 2, 3], :same), 'an array parameter refilled from a slip';
is-deeply @given, [1, 2, 3], '... leaves the argument alone';
my %from = p => [4, 5];
is-deeply last-of({ $o.slip-from(:p(@given), :%from) }), [4, 5], '... from another array';
%from<p>.push(6);
is-deeply $o.slip-from(:p(@given), :%from), [4, 5, 6], '... read on each call';
%from<p> = 9;
is-deeply $o.slip-from(:p(@given), :%from), [9], '... from a plain value';
%from<p> = [1, Nil, (2, 3)];
is-deeply $o.slip-from(:p(@given), :%from), [1, Any, (2, 3)], '... with a hole and a list in it';
%from<p>:delete;
is-deeply $o.slip-from(:p(@given), :%from), [Any], '... from a missing entry';
%from<p> = [7, 8];
is last-of({ $o.slip-loop(:p(@given), :%from) }), '6 7 8', 'a loop keeps the elements it started with';
is last-of({ $o.single(:x(3)) }), '4 3', 'a hash declared from one pair copies the value';
is last-of({ $o.given-attr }), 'no', 'an undefined attribute as a condition';
is last-of({ Plain.new(:inner($o)).given-attr }), 'yes', '... and an object in it';

class Outer { }
class Default {
    method one { 1 }
    method type(:$t = Whatever) { self.one; $t.^name }
    method own(:$t = Outer) { self.one; $t === Outer }
    method is-whatever(:$t = Whatever) { self.one; $t.isa(Whatever) ?? 'w' !! 'other' }
}
is last-of({ Default.type }), 'Whatever', 'a type name as a default';
is last-of({ Default.new.type }), 'Whatever', '... of a method on an instance';
is last-of({ Default.new.type(:t(3)) }), 'Int', '... with an argument given';
is last-of({ Default.new.own }), True, 'a class of the program as a default';
is last-of({ Default.new.is-whatever }), 'w', '... tested in the body';
{
    my class Whatever { }
    my class Shadow {
        method one { 1 }
        method t(:$t = Whatever) { self.one; $t === Whatever }
    }
    is last-of({ Shadow.new.t }), True, 'a lexical class that shadows the name';
    is Default.new.is-whatever, 'w', '... does not reach another scope';
}

class Callee {
    method one { 1 }
    method m(:@p is copy, :$j is copy, :$context, Bool:D :fb(:$flag) = True, :$axis = Whatever) {
        $j = $j * 2 + self.one;
        @p.push($j);
        %(:@p, :$j, f => $flag, c => $context.^name)
    }
}
class Rest is Callee {
    method m(:$j, *%rest) { self.one; %rest<p>.push($j); %(p => %rest<p>.List, :$j) }
}
class Caller {
    has $.to;
    method go(:@p is copy, :$j is copy) {
        my %r = $.to.m(:@p, :$j, context => self, :!flag);
        my $seen = "@p[] $j";
        @p = |%r<p>;
        $j = %r<j>;
        %(:@p, :$j, :$seen, f => %r<f>, c => %r<c>)
    }
}
my %got = last-of({ Caller.new(:to(Callee.new)).go(:p[1, 2], :j(3)) });
is-deeply %got<p j seen>, ([1, 2, 7], 7, '1 2 3'), 'variables passed on by name to a copying callee';
is-deeply %got<f c>, (False, 'Caller'), '... next to plain named arguments';
%got = last-of({ Caller.new(:to(Rest.new)).go(:p[1, 2], :j(3)) });
is-deeply %got<p j seen>, ([1, 2, 3], 3, '1 2 3 3'), '... to one that takes them in a slurpy hash';

class Rows {
    has @.rows;
    method len($i) { @!rows[$i].elems }
    method first-key(%h) { %h<k>.elems }
}
is last-of({ Rows.new(:rows([1, 2], [3],)).len(1) }), 1, 'a method on an element';
is last-of({ Rows.new.first-key({ k => [1, 2, 3] }) }), 3, '... and on an entry';
{
    # A type declared while the body runs does not change what the call bound.
    class Declares {
        method one { 1 }
        method t($n, :$t = Whatever) {
            my $x = self.one + $n;
            EVAL 'class LateType { }' if $n;
            ($t.^name, $x)
        }
    }
    my $d = Declares.new;
    last-of({ $d.t(0) });
    is-deeply $d.t(1), ('Whatever', 2), 'a type declared by the body after the default was bound';
}

# From here on the program has a method that takes its invocant raw.
class Holder {
    has %.h;
    method one { 1 }
    method set($k) { self.one; %!h{$k}.become(5); %!h{$k} }
}
{
    use MONKEY-TYPING;
    augment class Int { method become(\SELF: $v) { SELF = $v } }
}
is last-of({ Holder.new(:h({ a => 1 })).set('a') }), 5, 'a raw invocant is the entry itself';

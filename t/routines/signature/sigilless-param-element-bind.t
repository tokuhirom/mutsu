use Test;

# Binding an element to a sigilless parameter (`%h{$k} := v` with `Mu \v`)
# binds the caller's container that `\v` names, in a sub and in a method,
# while a parameter bound to a plain value stays read-only through the
# element. From ArrayHash's `BIND-KEY($key, Mu \value)`; expected values are
# rakudo 2026.11's (#21067).

plan 8;

sub bk(%h, $k, Mu \v) { %h{$k} := v }
my %plain;
my $c = 1;
bk(%plain, 'x', $c);
$c = 2;
is %plain<x>, 2, 'a hash element bound in a sub follows the caller variable';

sub bp(@a, Mu \v) { @a[0] := v }
my @a;
my $e = 1;
bp(@a, $e);
$e = 2;
is @a[0], 2, 'an array element bound in a sub follows the caller variable';

sub g(Mu \v) { my %h; %h<a> := v; %h<a> = 7 }
my $d = 1;
g($d);
is $d, 7, 'a write through the element reaches the caller variable';

class H does Associative {
    has %!h;
    method BIND-KEY($key, Mu \value) is raw { %!h{$key} := value }
    method AT-KEY($key) is raw { %!h{$key} }
}
my $b = 42;
my %hash := H.new;
%hash<a> := $b;
$b = 10;
is %hash<a>, 10, 'a user BIND-KEY binds the caller container';

class C { method m(Mu \v) { my %h; %h<a> := v; %h<a> = 8 } }
my $f = 1;
C.m($f);
is $f, 8, 'the same through a method parameter';

my \x = 5;
my %q;
%q<a> := x;
is %q<a>, 5, 'a term bound to a value binds that value';
dies-ok { %q<a> = 6 }, 'the element bound to a plain value is read-only';

sub lit(Mu \v) { my %h; %h<a> := v; %h<a> = 1 }
dies-ok { lit(5) }, 'a parameter bound to a literal stays read-only through the element';

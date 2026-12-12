use Test;

# An element store through an accessor (`$o.conv{k} = v`) onto an object whose
# `AT-KEY` is a `handles` forwarder reaches the delegate's own element, as the
# variable-rooted `$k{k} = v` does (#20789).

plan 4;

my $int = sub ($) { 1 };

class K { has %!conv{Mu:U} handles <AT-KEY EXISTS-KEY> }
class D { has $.conv = K.new }
my $d = D.new;
$d.conv{Int} = $int;
ok $d.conv{Int} === $int, 'a class forwarding AT-KEY takes the store';
ok $d.conv{Int}:exists, 'and the key exists afterwards';

role TC does Associative { has %!conv{Mu:U} handles <AT-KEY EXISTS-KEY> }
class R does TC { }
class E { has $.conv = R.new }
my $e = E.new;
$e.conv{Str} = $int;
ok $e.conv{Str} === $int, 'a role-composed forwarder takes the store';
nok $e.conv{Int}:exists, 'and only that key';

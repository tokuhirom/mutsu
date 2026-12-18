use v6;
use Test;

# A substitution's replacement that is an object is stringified through its
# own `.Str`, as rakudo does (Sprockets' dependency walker, #22560).

plan 4;

class F { method Str { 'FILE' } }
my $c = "a\n//= require x\nb";

is (S:g[^^ '//=' <.ws> require <.ws> (.*?) [\n|$]] = F.new given $c), "a\nFILEb",
    'S///= with an object replacement';
is $c.subst(/x/, F.new), "a\n//= require FILE\nb", '.subst with an object replacement';
is $c.subst(/x/, { F.new }), "a\n//= require FILE\nb", '.subst with a block returning an object';
my $d = $c;
$d ~~ s/x/{ F.new }/;
is $d, "a\n//= require FILE\nb", 's/// with a block returning an object';

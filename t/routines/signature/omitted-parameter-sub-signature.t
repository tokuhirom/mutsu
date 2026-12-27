use Test;

# An omitted parameter with a sub-signature takes that signature's values from
# an empty argument, so its defaults and its required parts apply.

plan 25;

sub named-hash(:%o (:$x = 5, :$y = $x + 1)) { "$x $y" }
is named-hash(), '5 6', 'defaults of an omitted :%o';
is named-hash(o => {x => 2}), '2 3', 'defaults of a passed :%o';

sub no-default(:%o (:$x)) { $x }
ok no-default() === Any, 'a named part without a default is Any';

sub named-array(:@o ($x = 5, $y?)) { $x, $y }
is-deeply named-array(), (5, Any), 'defaults of an omitted :@o';

sub named-scalar(:$o ($x = 5)) { $x }
is named-scalar(), 5, 'defaults of an omitted :$o';

sub optional-array(@o? ($x = 5)) { $x }
is optional-array(), 5, 'defaults of an omitted @o?';
is optional-array([3]), 3, 'and of a passed one';
sub optional-hash(%o? (:$x = 5)) { $x }
is optional-hash(), 5, 'defaults of an omitted %o?';
sub optional-scalar($o? (:$x = 5)) { $x }
is optional-scalar(), 5, 'defaults of an omitted $o?';

sub with-default(:%o (:$x = 5) = {x => 7}) { $x }
is with-default(), 7, 'the default of the parameter is taken apart';
sub renamed(:o(%p) (:$x = 5)) { $x }
is renamed(), 5, 'a sub-signature after an alias';
is renamed(o => {x => 6}), 6, 'and with an argument';

sub nested(:%o (:%p (:$x = 5))) { $x }
is nested(), 5, 'nested sub-signatures';
is nested(o => {p => {x => 3}}), 3, 'and with an argument';

sub slurpy(:%o (:$x = 5, *%rest)) { $x ~ %rest.elems }
is slurpy(), '50', 'a slurpy part is empty';

class A { method m(:%o (:$x = 5)) { $x } }
is A.m, 5, 'a method';
my &block = -> :%o (:$x = 5) { $x };
is block(), 5, 'a pointy block';
multi m(:%o (:$x = 5)) { $x }
is m(), 5, 'a multi';

sub required-named(:%o (:$x!)) { $x }
throws-like { required-named() }, Exception, message => /"Required named argument 'x' not passed"/,
    'a required named part';
sub required-positional(:$o ($a, $b)) { $a }
throws-like { required-positional() }, Exception, message => /'Too few positionals'/,
    'a required positional part';

sub alias(%o (:n($p), :k(:l($z)))) { $p, $z }
is-deeply alias({}), (Any, Any), 'omitted aliases inside a sub-signature';
is-deeply alias({n => 1, l => 3}), (1, 3), 'and passed ones';

is (sub (:%o! (:$x = 5)) { }).signature.raku, ':(:%o! (Any :$x = 5))', '! comes before the parts';
is (sub ($o? is copy ($x)) { }).signature.raku, ':($o? is copy (Any $x))', '? and traits do too';
is (sub (:n($p)! ($x)) { }).signature.raku, ':(:n($p)! (Any $x))', '! of an alias';

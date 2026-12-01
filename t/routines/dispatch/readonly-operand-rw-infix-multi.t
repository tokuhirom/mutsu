use Test;

# A user-defined infix multi with an `is rw` candidate and an `is readonly`
# sibling (Red's `infix:<eq>` pair) picks the readonly one for a readonly
# operand, however that operand was declared (#19724). An infix operand
# reaches dispatch as a VarRef, so the readonly verdict must come from the
# VarRef's own name, as it does in the binder. Expected values are the
# `raku` output.

plan 12;

class AST {}
multi infix:<eqx>(AST $a, Str() $b is rw) { "rw:$b" }
multi infix:<eqx>(AST $a, Str() $b is readonly) { "ro:$b" }

sub pos($s) { AST eqx $s }
sub named(:$to) { AST eqx $to }
sub renamed(:from($lang)) { AST eqx $lang }
sub defaulted(:from($lang) = "eng") { AST eqx $lang }
sub copied(:from($lang) is copy) { AST eqx $lang }

is AST eqx "pt", 'ro:pt', 'a literal operand takes the readonly candidate';
is pos("a"), 'ro:a', 'a readonly positional parameter';
is named(:to<b>), 'ro:b', 'a readonly named parameter';
is renamed(:from<c>), 'ro:c', 'a readonly renamed named parameter';
is defaulted(), 'ro:eng', 'a renamed named parameter bound to its default';
is defaulted(:from<e>), 'ro:e', 'a supplied renamed named parameter with a default';
is copied(:from<f>), 'rw:f', 'an `is copy` renamed named parameter is writable';
my $v = "v";
is AST eqx $v, 'rw:v', 'a variable operand takes the rw candidate';
is { AST eqx $^x }("blk"), 'ro:blk', 'a placeholder parameter';

# A lone rw candidate still rejects a readonly operand, as in rakudo: the
# multi has no candidate taking it.
multi infix:<rwonly>(Str $a, Str $b is rw) { $b = 'w' }
sub forward(:from($lang)) { 'a' rwonly $lang }
throws-like { forward(:from<x>) }, X::Multi::NoMatch,
    'an rw-only infix multi still rejects a readonly renamed parameter';
my $w = 'z';
'a' rwonly $w;
is $w, 'w', 'an rw-only infix writes through a variable operand';

# Same through a method-call chain operand, Red's actual shape.
class Row { has $.lang }
sub lang-of(:from($lang)) { AST eqx Row.new(:lang($lang)).lang }
is lang-of(:from<pt>), 'ro:pt', 'a readonly attribute accessor result';

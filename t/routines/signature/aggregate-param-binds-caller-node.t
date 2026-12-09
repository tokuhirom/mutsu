use Test;

# ADR-19693 stage 4: an `@`/`%` parameter, and a `$` parameter handed an
# `@`/`%` variable, bind the caller's own Array/Hash node. Nothing is written
# back by name at exit: the callee's mutations, a whole-aggregate `=`
# included, land in that one node. The identity checks pin that the binder
# does not copy it (an object hash used to be re-tagged into a copy).

plan 14;

my %o{Mu};
sub oh-id(%h) { %h.WHICH eq %o.WHICH }
ok oh-id(%o), 'an object-hash % parameter is the caller-s hash';
like %o.WHICH, /'Hash[Any,Mu]'/, 'and the caller-s hash keeps its type';

my @a = 1, 2;
sub a-id(@q) { @q.WHICH eq @a.WHICH }
ok a-id(@a), 'an @ parameter is the caller-s array';
sub s-id($n) { $n.WHICH eq @a.WHICH }
ok s-id(@a), 'a $ parameter handed an @ variable is the caller-s array';
sub n-id(:$n) { $n.WHICH eq @a.WHICH }
ok n-id(n => @a), 'a named $ parameter handed an @ variable is the caller-s array';

sub s-assign($n) { $n = 5 }
dies-ok { s-assign(@a) }, 'the $ parameter is still readonly';
is-deeply @a, [1, 2], 'and the caller is unchanged';

sub s-item($n) { $n.raku }
is s-item(@a), '$[1, 2]', 'the $ parameter is an item';

sub s-bind($n) { my @b := @$n; @b.push(3) }
s-bind(@a);
is-deeply @a, [1, 2, 3], 'a := through the $ parameter reaches the caller';

sub a-assign(@q) { @q = 7, 8 }
my $alias = @a;
a-assign(@a);
is-deeply @a, [7, 8], 'a whole-array = in the callee reaches the caller';
is-deeply $alias, [7, 8], '...and every alias of the array';

class K {}
sub oh-store(%h) { %h{K} = 1 }
oh-store(%o);
is %o{K}, 1, 'an object-hash store through the parameter reaches the caller';
is %o.keys.map(*.^name).join(','), 'K', '...keyed by the object';

sub oh-assign(%h) { %h = (a => 1) }
oh-assign(%o);
is %o.keys.map(*.^name).join(','), 'Str', 'a whole-hash = in the callee reaches the caller';

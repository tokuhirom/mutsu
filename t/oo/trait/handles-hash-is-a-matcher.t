use Test;

plan 4;

# A Hash given to `handles` is a matcher, as in rakudo: a method whose name
# is a key is delegated under that same name; the values do not rename
# (#22991). A Pair or a list of Pairs still renames.
class A { method up { "A.up" }; method uc { "A.uc" }; method zz { "A.zz" } }

class C { has $.a handles { up => "uc" } = A.new }
is C.new.up, 'A.up', 'a hash literal delegates its keys by name';
nok C.new.^can('zz'), 'a name that is no key is not delegated';

my %h = up => "uc";
class G { has $.a handles %h = A.new }
is G.new.up, 'A.up', 'a hash variable too';

class D { has $.a handles (up => "uc") = A.new }
is D.new.up, 'A.uc', 'a list of pairs renames';

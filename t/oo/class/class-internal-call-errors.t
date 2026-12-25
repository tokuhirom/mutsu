use Test;

# An error in a method that the language calls by itself is the program's
# (#24236).

plan 36;

my &dies = -> &code, $what { throws-like &code, X::Method::NotFound, $what, method => 'nosuch' };
my class Quiet { method print(*@) { True }; method flush { }; method nl-out { "\n" }; method say(*@) { True } }

class G { method gist { self.nosuch } }
class S { method Str  { self.nosuch } }
class R { method raku { self.nosuch } }
{
    my $*OUT = Quiet.new;
    my $*ERR = Quiet.new;
    dies { say G.new },              'say';
    dies { say 1, G.new },           'say of two';
    dies { say [G.new] },            'say of an array';
    dies { say (a => G.new) },       'say of a pair';
    dies { say {a => G.new} },       'say of a hash';
    dies { note G.new },             'note';
    dies { G.new.say },              '.say';
    dies { print S.new },            'print';
    dies { put S.new },              'put';
    dies { put 'x', S.new },         'put of two';
    dies { put [S.new, 1] },         'put of an array';
}
dies { [R.new].raku },               '.raku of an array';
dies { (R.new, 1).raku },            '.raku of a list';
dies { (R.new, 1).Seq.raku },        '.raku of a Seq';
dies { $[R.new, 1].raku },           '.raku of an item';
dies { %(a => R.new).raku },         '.raku of a hash';
dies { (a => R.new).raku },          '.raku of a pair';
dies { \(R.new).raku },              '.raku of a Capture';
dies { \(:a(R.new)).raku },          '.raku of a named argument';
dies { set(R.new).raku },            '.raku of a Set';
dies { my Any %h{Any}; %h{R.new} = 1; %h.raku }, '.raku of an object hash key';
dies { my R %h; %h<a> = R.new; %h.raku }, '.raku of a typed hash';
dies { my R @a = R.new; @a.raku },   '.raku of a typed array';
dies { my class H { has $.x = R.new }; H.new.raku }, '.raku of an attribute';

class K { method sink { self.nosuch }; method new { self.bless } }
dies { K.new; 1 },                   'sink';
dies { (1 but role { method sink { self.nosuch } }); 1 }, 'sink of a mixin';

class E {
    method EXISTS-KEY($) { self.nosuch }
    method EXISTS-POS($) { self.nosuch }
}
dies { E.new<x>:exists },            ':exists of a key';
dies { E.new[0]:exists },            ':exists of an index';

# A value without the method, or with a candidate that does not fit, still
# answers what the language gives it.
class Multi { multi method gist(Int $) { 'int' }; multi method Str(Int $) { 'int' } }
is Multi.new.gist, 'Multi.new', 'a gist for other arguments leaves the inherited one';
like Multi.new.Str, /^ 'Multi<'/, 'a Str for other arguments leaves the inherited one';
is-deeply (class { }.new<x>:exists), False, 'no EXISTS-KEY';
lives-ok { my $o = R.new; my Int $x; try $x = $o }, 'a failed type check does not ask twice';
my class C { has $.c is rw }
my $c = C.new; $c.c = $c;
like $c.raku, /'C'/, 'a cycle still renders';

class Stack is Array { multi method push(Str $x) { 'str' }; multi method gist(Int $x) { 'int' } }
my $stack = Stack.new;
is $stack.push('a'), 'str', 'the candidate of an Array subclass that fits';
$stack.push(5);
is $stack.gist, '[5]', 'the inherited push and gist for other arguments';
class Copied { has $.x; multi method clone(Int $x) { 'int' } }
is Copied.new(x => 3).clone.x, 3, 'clone';

# A named parameter's default that is an expression runs in the finished frame
# of the call, without a scope of its own unless it needs one (ADR-22989).
use Test;

plan 37;

our $EPS = 0.5;
my $lexical = 10;

sub literal(:$t = 2 * 3) { $t }
sub package-var(:$t = $EPS) { $t }
sub renamed(:tol(:$tolerance) = 2 * $EPS) { $tolerance }
sub earlier(:$a = 2, :$b = $a + 1, :$c = $a * $b) { "$a $b $c" }
sub positional($x, :$t = $x * 2) { $t }
sub outer(:$t = $lexical ~ '!') { $t }

for ^3 -> $round {
    is literal(), 6, "constant expression, round $round";
    is package-var(), 0.5, "package variable, round $round";
    is renamed(), 1, "renamed parameter, round $round";
    is earlier(), '2 3 6', "defaults read earlier named, round $round";
    is earlier(b => 5), '2 5 10', "a given one is not replaced, round $round";
}
is positional(4), 8, 'default reads a positional';
is positional(4, t => 1), 1, 'given value wins';
is renamed(tol => 7), 7, 'renamed, given';

# The default is evaluated at each call.
$EPS = 4;
$lexical = 11;
is package-var(), 4, 'sees the new value of a package variable';
is renamed(), 8, 'renamed sees it too';
is outer(), '11!', 'sees the new value of a lexical';

# A default sees its own parameter as undefined.
{
    my $own = 'outer';
    sub own-name(:$own = $own // 'undef') { $own }
    sub own-leaf(:o(:$own) = $own // 'undef') { $own }
    is own-name(), 'undef', 'a default does not see an outer variable of its name';
    is own-leaf(), 'undef', 'nor of the name a rename binds';
}

# The value is checked and is a value, not the variable.
sub typed(Int :$n = 1.5 + 1) { $n }
throws-like { typed() }, X::TypeCheck, 'the default is type-checked';
sub copied(:$n is copy = $lexical + 0) { $n++; $n }
is copied(), 12, 'is copy';
is copied(), 12, 'is copy, again';
is $lexical, 11, 'the source is unchanged';
sub plain(:$n = $lexical) { $n = 1 }
dies-ok { plain() }, 'a default from a variable is still readonly';
is $lexical, 11, 'the source is still unchanged';

# Containers of an array default.
sub arr(:@a = (1, 2, 3)) { @a.elems }
is arr(), 3, 'array parameter';

# User operators and warnings run like anywhere else.
sub infix:<plus>($a, $b) { $a + $b + 100 }
sub user-op(:$t = $lexical plus 1) { $t }
is user-op(), 112, 'user operator';
sub fails(:$t = Any + 1) { $t }
is (quietly fails()), 1, 'a warning in a default resumes';

# Methods.
class C {
    has $.k = 3;
    method m(:$t = 2 * $EPS) { $t }
    method k2(:$t = $!k + 1) { $t }
    method chain(:$a = 2, :$b = $a * 5) { $a + $b }
    method own(:$t = self.k * 2) { $t }
}
my $c = C.new;
is $c.m, 8, 'method: package variable';
is $c.m(t => 1), 1, 'method: given';
is $c.k2, 4, 'method: attribute';
is $c.chain, 12, 'method: earlier named';
is $c.own, 6, 'method: self';

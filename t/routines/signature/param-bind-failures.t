use Test;

# How a call whose binding fails reports it: the exception, its message, and
# the routines of the backtrace. Each shape runs several times, since the
# first call of a site takes another path than the later ones.
# See docs/adr/23784 D3.

sub fails-as(&call, $exception, $message, @routines, $shape) {
    for 1..3 {
        my $error;
        { call(); CATCH { default { $error = $_ } } }
        my $what = "$shape (call $_)";
        is $error.^name, $exception, "$what: the exception";
        is $error.message.lines.head, $message, "$what: the message";
        # The frames above the call; Rakudo adds its own `throw` and `die`.
        my @frames = $error.backtrace.list.map(*.subname)
            .grep(* ne any('throw', 'throw_or_die', 'die', '', '<anon>'));
        is @frames.head(@routines.elems), @routines, "$what: the backtrace";
    }
}

my constant Binding = 'X::TypeCheck::Binding::Parameter';
my constant WrongType = "Type check failed in binding to parameter '\$b'; expected Int but got Str (\"x\")";
sub where-says($name, $got) {
    "Constraint type check failed in binding to parameter '\$$name'; expected anonymous constraint to be met but got Int ($got)"
}

sub dying { die 'no default' }
my ($one, $minus, $str) = 1, -1, 'x';

# --- only ---
sub f-type($a, Int $b = 1) { 'body' }
sub f-where($a where * > 0, $b = 2) { 'body' }
sub f-default($a, $b = dying()) { 'body' }
sub f-default-where($a, $b where * > 5 = $a) { 'body' }
fails-as { f-type($one, $str) }, Binding, WrongType, ['f-type'], 'sub, a wrong type';
fails-as { f-where($minus) }, Binding, where-says('a', -1), ['f-where'], 'sub, a where';
fails-as { f-default($one) }, 'X::AdHoc', 'no default', ['dying', 'f-default'], 'sub, a default that dies';
fails-as { f-default-where($one) }, Binding, where-says('b', 1), ['f-default-where'], 'sub, a default its where refuses';
is f-default(1, 2), 'body', 'a passed argument leaves the dying default alone';
is f-default-where(9), 'body', 'a default its where accepts';

# --- a sub called through a variable ---
my &v-type = &f-type;
my &v-default = &f-default;
fails-as { v-type($one, $str) }, Binding, WrongType, ['f-type'], '&f, a wrong type';
fails-as { v-default($one) }, 'X::AdHoc', 'no default', ['dying', 'f-default'], '&f, a default that dies';

# --- multi ---
multi m-type($a, Int $b = 1) { 'body' }
multi m-default($a, $b = dying()) { 'body' }
fails-as { m-type($one, $str) }, 'X::Multi::NoMatch',
    'Cannot resolve caller m-type(Int:D, Str:D); none of these signatures matches:', [], 'multi, a wrong type';
fails-as { m-default($one) }, 'X::AdHoc', 'no default', ['dying', 'm-default'], 'multi, a default that dies';

# --- method ---
class C {
    method type($a, Int $b = 1) { 'body' }
    method where($a where * > 0, $b = 2) { 'body' }
    method default($a, $b = dying()) { 'body' }
    method default-where($a, $b where * > 5 = $a) { 'body' }
}
# A warm site leaves the method's own frame out, so no routine is named here.
fails-as { C.type($one, $str) }, Binding, WrongType, [], 'method, a wrong type';
fails-as { C.where($minus) }, Binding, where-says('a', -1), ['where'], 'method, a where';
fails-as { C.default($one) }, 'X::AdHoc', 'no default', ['dying', 'default'], 'method, a default that dies';
fails-as { C.default-where($one) }, Binding, where-says('b', 1), ['default-where'], 'method, a default its where refuses';

# --- closure ---
my &c-type = -> $a, Int $b = 1 { 'body' };
my &c-where = -> $a where * > 0, $b = 2 { 'body' };
my &c-default = -> $a, $b = dying() { 'body' };
fails-as { c-type($one, $str) }, Binding, WrongType, [], 'closure, a wrong type';
fails-as { c-where($minus) }, Binding, where-says('a', -1), [], 'closure, a where';
fails-as { c-default($one) }, 'X::AdHoc', 'no default', ['dying'], 'closure, a default that dies';

done-testing;

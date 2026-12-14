use Test;

# A method with a builtin return type (`--> Str`) checks what it returns on
# every call, also once its call site has settled on a plan.

plan 9;

class P {
    has $.n;
    method name(--> Str) { "x$!n" }
    method bad(--> Str) { $!n }
    method maybe(--> Str) { $!n > 2 ?? "big" !! Nil }
    method num(--> Int:D) { $!n * 2 }
    method fails(--> Str) { fail "nope" }
    method cool(--> Cool) { $!n %% 2 ?? "even" !! $!n }
}

my $p = P.new(n => 3);
is (^10).map({ $p.name }).unique.join, 'x3', 'Str return, repeated at one call site';
for ^5 { $p.name }
throws-like { $p.bad }, X::TypeCheck::Return, 'an Int returned from --> Str dies';
my $fails = 0;
for ^5 { try { $p.bad; CATCH { default { $fails++ } } } }
is $fails, 5, 'the check holds on every call from a warmed site';
is $p.maybe, 'big', 'Str value passes';
is P.new(n => 1).maybe, Nil, 'Nil passes a Str return type';
is $p.num, 6, '--> Int:D passes a definite Int';
nok $p.fails.defined, 'a Failure passes the return check';
is $p.cool, 3, 'Int passes --> Cool';
is P.new(n => 4).cool, 'even', 'Str passes --> Cool';

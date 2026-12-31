use Test;

plan 32;

# A routine closes over the file's `$z`. A caller's own `$z`, bound with `:=`
# to a parameter or to another variable, has nothing to do with it.
# The symbolic lookup below keeps every variable reachable by name.
sub unused { CALLER::MY::('\z') }

{
    my $z = 1;
    sub wr { $z = $z + 1; $z }
    sub through { wr() }
    sub g($p) { my $z := $p; wr() ~ $z }
    sub h($p) { my $z := $p; through() ~ $z }
    sub b($p) { my $z := $p; my &c = { wr() }; c() ~ $z }
    is g(9), '29', 'an assignment';
    is h(9), '39', '... in a routine called by a routine';
    is b(9), '49', '... in a routine called by a closure';
    is $z, 4, '... reaches the variable';
}

my $z = 1;
sub reset { $z = 1 }
sub assign { $z = $z + 1; $z }
sub append { $z ~= 'a'; $z }
sub bind { my $r := $z; $r = 5; $z }
sub bind-term { my \r = $z; r = 5; $z }
sub inc($x is rw) { $x++ }
sub inc-raw($x is raw) { $x++ }
sub inc-term(\x) { x++ }
sub pass-rw { inc($z); $z }
sub pass-raw { inc-raw($z); $z }
sub pass-term { inc-term($z); $z }

for &assign => 2, &append => '1a', &bind => 5, &bind-term => 5, &pass-rw => 2, &pass-raw => 2, &pass-term => 2 -> $case {
    my &f = $case.key;
    sub to-parameter($p) { my $z := $p; f() ~ $z }
    sub to-variable { my $p = 9; my $z := $p; f() ~ $z ~ $p }
    reset;
    is to-parameter(9), $case.value ~ 9, &f.name ~ ', the caller has bound its own to a parameter';
    reset;
    is to-variable(), $case.value ~ 99, &f.name ~ ', the caller has bound its own to a variable';
}

module M {
    my $z = 1;
    our sub bind { my $r := $z; $r++; $z }
}
{
    sub g($p) { my $z := $p; M::bind() ~ $z }
    sub h { my $p = 9; my $z := $p; M::bind() ~ $z ~ $p }
    is g(9), '29', 'a variable of a module';
    is h(), '399', '... beside a variable bound to a variable';
}

# A closure that binds a captured variable leaves the caller's own one alone.
{
    my $z = 1;
    my &c = { my $r := $z; $r = 5; $z };
    sub plain { my $z = 9; c(); $z }
    sub parameter($z) { c(); $z }
    sub bound($p) { my $z := $p; c(); $z }
    sub chained { my $p = 9; my $z := $p; c(); $z ~ $p }
    is plain(), 9, 'a variable of the caller';
    is parameter(9), 9, 'a parameter of the caller';
    is bound(9), 9, 'a variable bound to a parameter of the caller';
    is chained(), 99, 'a variable bound to another one of the caller';
    is $z, 5, 'the captured variable is written';
    sub handed-on($x is rw) { $x++ }
    my &h = { handed-on($z); $z };
    sub around($p) { my $z := $p; h() ~ $z }
    is around(9), '69', 'a closure that passes its variable to an is rw parameter';
}

# The caller's own binding stays read-only.
{
    sub f($p) { my $z := $p; $z = 3 }
    throws-like { f(9) }, X::AdHoc, 'the bound variable itself';
    sub c($p) { my $z := $p; my &c = { $z = 3 }; &c }
    throws-like { c(9)() }, X::AdHoc, 'in a closure that outlives the call';
    sub n($p) { my $z := $p; sub inner { $z = 3 }; inner() }
    throws-like { n(9) }, X::AdHoc, 'in a nested sub';
    sub r($p) { my $z := $p; my &c = { my $r := $z; $r = 3 }; c() }
    throws-like { r(9) }, X::AdHoc, 'through another bind';
    use MONKEY-SEE-NO-EVAL;
    sub e($p) { my $z := $p; EVAL '$z = 3' }
    throws-like { e(9) }, X::AdHoc, 'in an EVAL';
    sub w($p is rw) { my $z := $p; $z = 3 }
    my $q = 9;
    w($q);
    is $q, 3, 'a writable parameter';
}

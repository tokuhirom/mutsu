use Test;

plan 12;

# `return` in a block that a routine declared inside another one creates
# leaves that inner routine, on every call of the outer one.

sub apply(&f, $x) { f($x) }
sub thrice(&code) { (^3).map({ code() }).join(' ') }

sub no-arg() { sub i() { apply({ return 'in' }, 1); 'no' }; i() ~ '!' }
is thrice(&no-arg), 'in! in! in!', 'an inner sub without parameters';

sub with-arg() { sub i($v) { apply({ return "in$_$v" }, 1); 'no' }; i(2) ~ '!' }
is thrice(&with-arg), 'in12! in12! in12!', 'with a parameter';

sub my-sub() { my sub i(Int $v, :$k) { apply({ return "in$v$k" }, 1); 'no' }; i(2, :k(3)) ~ '!' }
is thrice(&my-sub), 'in23! in23! in23!', 'a `my sub` with a named parameter';

sub slurps() { my sub i(*@v) { apply({ return "in@v[]" }, 1); 'no' }; i(4, 5) ~ '!' }
is thrice(&slurps), 'in4 5! in4 5! in4 5!', 'with a slurpy one';

sub as-value() { my sub i() { apply({ return 'in' }, 1); 'no' }; my &j = &i; j() ~ '!' }
is thrice(&as-value), 'in! in! in!', 'called through a variable';

sub in-first() { my sub i() { (1, 2, 3).first({ return "in$_" if $_ == 2 }); 'no' }; i() ~ '!' }
is thrice(&in-first), 'in2! in2! in2!', 'from the block of `.first`';

sub outer-return() { my sub i(&g) { g(); 'no' }; i({ return 'out' }); 'late' }
is thrice(&outer-return), 'out out out', 'a block of the outer sub leaves the outer sub';

sub two-inner() {
    my sub a() { apply({ return 'a' }, 1); 'no' }
    my sub b() { my $r = a(); apply({ return $r ~ 'b' }, 1); 'no' }
    b() ~ '!'
}
is thrice(&two-inner), 'ab! ab! ab!', 'two inner subs that call each other';

class C {
    method m() { my sub i() { apply({ return 'in' }, 1); 'no' }; i() ~ '!' }
}
is thrice({ C.new.m }), 'in! in! in!', 'an inner sub of a method';

sub recurses($n) { my sub i() { apply({ return $n }, 1); 'no' }; $n ?? i() ~ recurses($n - 1) !! i() }
is thrice({ recurses(3) }), '3210 3210 3210', 'the outer sub calls itself';

sub in-loop() { my @r; for ^3 -> $n { my sub i() { apply({ return $n }, 1); 'no' }; @r.push(i()) }; @r.join }
is thrice(&in-loop), '012 012 012', 'declared in a loop';

sub in-try() { my sub i() { try { apply({ return 'in' }, 1) }; 'no' }; i() ~ '!' }
is thrice(&in-try), 'in! in! in!', 'out of a `try`';

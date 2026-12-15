use Test;

# #20032: `Code` composes `Callable`, and the rest of the `Code` family
# (`Block`, `Routine`, `Sub`, `Method`, ...) reaches it through the MRO: their
# `.^roles` and their role-mixed values' list it. Expectations are rakudo
# 2026.11's (each asked in a fresh process; see docs/rakudo-divergences.md C8).

plan 15;

sub names(@roles) { @roles.map(*.^name).List }

is-deeply names(Code.^roles), ('Callable',), 'Code does Callable';
is-deeply names(Code.^roles(:local)), ('Callable',), '... composed by Code itself';
for Block, Routine, Sub, Method, Submethod, WhateverCode, Regex -> \T {
    is-deeply names(T.^roles), ('Callable',), "{T.^name} reaches it";
}
is-deeply names(Sub.^roles(:local)), (), 'Sub composes no role itself';

role R { }
is-deeply names((sub {} but R).^roles), <R Callable>, 'a role-mixed Sub lists both';
my $s = sub { };
$s does R;
is-deeply names($s.^roles), <R Callable>, '... and a Sub a role was done to';
is-deeply names((-> { } but R).^roles), <R Callable>, '... and a mixed Block';

role Named { method name { 'mixed' } }
my sub ordinary($x) { $x }
my $alias = &ordinary;
&ordinary does Named;
is-deeply ($alias,).».name, ('mixed',),
    'hyper dispatch sees the role composed into an existing routine alias';

# Last: on rakudo a `:!transitive` call grows the list a later `.^roles` reads
# (docs/rakudo-divergences.md C8).
is-deeply names(Sub.^roles(:!transitive)), ('Callable',), 'its nearest direct role is Callable';

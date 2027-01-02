use MONKEY;
use Test;
use lib 't/lib';
# The constants of a role use what the role imports, and its subs find each other
# beside a class that has variables of its own.

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢my role R { use BodyImportConstants; my constant C = KV; method c { C } }; say R.c｣,
    Q｢my role R { use BodyImportConstants; my constant C = (MK, KV); method c { C } }; say R.c｣,
    Q｢my role R { use BodyImportConstants; my constant %C = do { my %v; for (KV, MK).pairs { %v{.key} = .value }; %v }; method c { %C } }; say R.c<0 1>｣,
    Q｢my role R { use BodyImportConstants; my constant C = do { say "once"; KV }; method c { C } }; my class A does R { }; my class B does R { }; say A.c + B.c｣,
    Q｢my role R[::T] { use BodyImportConstants; my constant C = KV + 1; method c { C } }; say R[Int].c; say R[Str].c｣,
    Q｢my role R { use BodyImportConstants; my class K { has $.a = KV; my constant M = MK; method m { M } }; method c { K.new.a + K.m } }; say R.c; my class Z does R { }; say Z.c｣,
    Q｢my $KV = 3; my role R { use BodyImportConstants; my constant C = KV; method c { C } }; say R.c, $KV｣,
    Q｢my constant KV = 4; my role R { use BodyImportConstants; my constant C = KV; method c { C } }; say R.c, KV｣,
    Q｢use RoleImportedTable; my class A does RoleImportedTable { }; say A.names; say RoleImportedTable.names｣,
    Q｢my role F { sub ser(\o) { "ser" }; sub un($s) { EVAL($s) }; sub to($p) { ser($p) ~ un("$p + 1") }; method t($p) { to($p) } }; my class S does F { my $d = 1; method d { $d } }; say S.t(1), S.d｣,
    Q｢my $d = 9; my role F { sub ser(\o) { "ser" }; sub to($p) { ser($p) ~ $d }; method t($p) { to($p) } }; my class S does F { my $d = 1; method d { $d } }; say S.t(1), S.d｣,
    Q｢my $d = 9; my role F { sub ser(\o) { "ser" ~ $d }; sub to($p) { ser($p) }; method t($p) { &to($p) } }; my class S does F { my $d = 1; method ser { 2 } }; say S.t(1), S.ser｣,
    Q｢my $d = 9; my role F { multi s(Int) { "i" }; multi s(Str) { "s$d" }; method t($p) { s($p) } }; my class S does F { my $d = 1; }; my class U does F { my $d = 2; }; say S.t(1), S.t("a"), U.t("b")｣,
);
my @expected = (
    "8\n",
    "(9 8)\n",
    "(8 9)\n",
    "once\n16\n",
    "9\n9\n",
    "17\n17\n",
    "83\n",
    "84\n",
    "ab=1 de=2 fg=3\nab=1 de=2 fg=3\n",
    "ser21\n",
    "ser91\n",
    "ser92\n",
    "is9s9\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}

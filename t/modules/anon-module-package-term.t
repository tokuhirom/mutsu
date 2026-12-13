use Test;

plan 11;

# A brace-scoped `module` / `package` declarator is a term whose value is the
# package's type object (#21611).

is module { our $o = 1 }.^name, '<anon|1>', 'anonymous module term renders <anon|N>';

{
    my $m = module { our $p = 2 };
    is $m.WHO<$p>, 2, 'anonymous module term: its `our` lives in its stash';
    is $m.HOW.^name, 'Perl6::Metamodel::ModuleHOW', 'anonymous module term is a module';
}

is package { }.^name, '<anon>', 'anonymous package term renders <anon>';

{
    my $p = package { our $x = 5 };
    is $p.WHO<$x>, 5, 'anonymous package term: its `our` lives in its stash';
}

is (module AnonTermM { our $z = 3 }).^name, 'AnonTermM', 'named module in term position';
is AnonTermM::<$z>, 3, 'named module term is still installed';
is (package AnonTermP { }).^name, 'AnonTermP', 'named package in term position';

my $colons = module :: { };
ok $colons.^name.starts-with('<anon|'), 'module :: { } is anonymous';

# The statement form of an anonymous declarator is accepted too.
module { our $q = 1 };
pass 'statement-level anonymous module';
package { };
pass 'statement-level anonymous package';

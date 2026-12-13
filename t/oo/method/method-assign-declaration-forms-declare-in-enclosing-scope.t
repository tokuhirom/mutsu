use Test;

# A written `.=` declaration (`my T $x .= m(...)`, `my $x .= m(...)`) is one
# typed group (ADR-21128 slice 7, `Stmt::MethodAssignGroup`): it declares the
# variable in the enclosing scope in every position it can stand in.

plan 9;

class R { has $.v = 7 }

my R $r .= new;
is $r.v, 7, 'a typed .= declaration calls the method on the type';

sub reads-r { $r.v }
is reads-r(), 7, 'a routine closes over the declared variable';

my $plain .= new;
is $plain.raku, 'Any.new', 'an untyped .= declaration calls the method on Any';

my @a .= new(1, 2);
is @a.elems, 2, 'an array .= declaration';

is (my R $q .= new).v, 7, 'in expression position it is the declared value';
is $q.v, 7, 'and the variable stays declared in the enclosing scope';

my R $m .= new if True;
is $m.v, 7, 'under a statement modifier the declaration is unconditional';

my R $n .= new if False;
ok $n === R, 'a false modifier leaves the type object in the variable';

module M {
    our R $shared .= new;
}
is $M::shared.v, 7, 'an our .= declaration in a package body';

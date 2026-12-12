use Test;

# A plain role has one pun, as rakudo keeps one in the role's HOW: `R.^pun`,
# `R.new`, `R.bless`, a method called on `R` and `class C is R` all reach the
# same class (#20789).

plan 18;

role Q { has $.x = 1; method m { self } }

ok Q.m === Q.^pun, 'a method called on the role runs on R.^pun';
ok Q.new.WHAT === Q.^pun, 'R.new constructs an instance of R.^pun';
ok Q.new.WHAT === Q.m, 'R.new and R.m agree';
ok Q.bless.WHAT === Q.^pun, 'R.bless blesses R.^pun';
ok Q.^pun.new.WHAT === Q.^pun, 'the pun constructs its own instances';
is Q.m.WHICH, Q.^pun.WHICH, 'one WHICH for the pun';
is Q.^pun.^name, 'Q', 'the pun is named after the role';
is Q.new.^name, 'Q', 'so is its instance';
is Q.^pun.HOW.^name, 'Perl6::Metamodel::ClassHOW', 'the pun is a class';
ok Q.new ~~ Q, 'an instance of the pun does the role';
is Q.new(x => 5).x, 5, 'attributes initialize through the pun';
is Q.new.raku, 'Q.new(x => 1)', '.raku spells the role';

class C is Q { }
ok C.^parents[0] === Q.^pun, 'class C is R inherits R.^pun';

# A role body runs once, whichever spelling puns the role first.
my $runs = 0;
role Body { $runs++; method p { 'p' } }
Body.^pun;
Body.new;
Body.p;
is $runs, 1, 'the role body runs once for the one pun';

# Two declarations of one role name are two roles, with two puns.
{
    my role Twice { has $.a is required }
    is Twice.new(a => 1).a, 1, 'the first declaration puns its own role';
}
{
    my role Twice { has $.b }
    is Twice.new(b => 2).b, 2, 'a redeclaration puns the new role';
}

# `Mu.Str` names the type as the user spelled it.
role S { method Str { 'S:' ~ callsame } }
ok S.new.Str.starts-with('S:S<'), 'callsame from a pun method reaches Mu.Str';
my class K { }
ok K.new.Str.starts-with('K<'), 'a lexical class instance stringifies by its name';

use Test;

# An `is built(:bind)` attribute keeps its trait when its role reaches the
# class through another role, so the constructor binds the argument (#21689).

plan 6;

my @a = 1, 2;
role T { has Mu $.result is built(:bind) is rw; method r { $!result.raku } }
role E does T { }
role P[$x] does T { }
class C does E { }

is E.new(result => @a).r, '[1, 2]', 'a punned role that does the role';
is C.new(result => @a).r, '[1, 2]', 'a class composing it through another role';
is P[1].new(result => @a).r, '[1, 2]', 'a punned parametric role';
is E.new(result => @a).result.raku, '[1, 2]', 'the accessor too';
ok C.new(result => @a).result =:= @a, 'the attribute is bound to the argument';

role U { has $.v is built(:bind); }
role V does U { }
my $s = 5;
my $o = V.new(v => $s);
$s = 6;
is $o.v, 6, 'a bound scalar attribute sees the caller variable';

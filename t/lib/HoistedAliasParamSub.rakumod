unit module HoistedAliasParamSub;

# A compound-named class the module declares, re-exported through a
# `constant` alias, and a plain (not `our`, not `multi`) exported sub whose
# parameter names the alias (#21926).
class Inner::Thing { has $.v }

my constant Thing is export = Inner::Thing;

sub take-thing(Thing $x) is export { 'took ' ~ $x.v }
sub take-thing-d(Thing:D $x) is export { 'definite ' ~ $x.v }

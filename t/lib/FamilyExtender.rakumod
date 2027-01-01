unit module FamilyExtender;
use FamilyProvider;
multi fam(Str $s) { "extender $s" }
our sub via($n) is export { fam($n) }

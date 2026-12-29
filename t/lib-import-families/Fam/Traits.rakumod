unit module Fam::Traits;
role Numbered { has $.num is rw }
multi sub trait_mod:<is>(Attribute $a, :$field!) is export { $a does Numbered; $a.num = $field }

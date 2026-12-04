# A bare file exporting `multi infix:<div>` candidates with no `proto`: they
# join the core operator (#20131's control case).
multi sub infix:<div>(Str $a, Str $b) is export { "$a/$b" }

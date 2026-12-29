class Fam::Format {
    my %letters = a => 1, b => 2;
    my $letters = %letters.keys.sort.join('|');
    my regex spec { '%' $<sp>=[<$letters>] }
    sub fill(Str $f is copy) is export(:FORMAT) { $f.subst(&spec, -> (:$sp) { %letters{$sp} }, :g).Str }
}

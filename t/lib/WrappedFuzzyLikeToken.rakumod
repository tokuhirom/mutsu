# A module that exports a wrapped lexical token, as Regex::FuzzyToken does:
# each `sub EXPORT` call declares a fresh token that closes over the
# routines of its scope, wraps it, and exports the wrapped `&fz`.
sub EXPORT {
    role Picked[$pick, $seen] {
        method seen { $seen }
        method Str  { $pick }
    }
    sub score(\a, \b) { (a.comb ∩ b.comb) / (a.comb ∪ b.comb) }
    my token fz(*@words) {
        :my $capture;
        { $capture = (@words.tail ~~ Regex) ?? @words.pop !! /\w+/ }
        $<subject>=$capture
        <?{
            my @scored = @words.map({ $^w, score($^w, $<subject>.Str) }).sort(*.tail);
            $*seen = $<subject>.Str;
            $*pick = @scored.tail[0];
            @scored.tail[1] >= 0.5;
        }>
    }
    &fz.wrap(sub (|) {
        my $*seen;
        my $*pick;
        my $match = callsame;
        $match ?? $match but Picked[$*pick, $*seen] !! $match
    });
    Map.new('&fz' => &fz)
}

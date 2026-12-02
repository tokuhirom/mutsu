unit module ParamChunksProbe;

# Parameters whose `where` clauses, defaults and shapes compile to chunks
# (ADR-0133); a cached compile carries them encoded.
sub small(Int $n where * < 100) is export { "small $n" }
sub ranged(Int $n where { $_ %% 2 }, :$scale = $n * 10) is export { "$n:$scale" }
sub shaped(@row[3]) is export { @row.elems }
sub never-called(Str $s where *.chars > 3, :$x = $s.uc) is export { $x }

our sub probe() is export {
    my @out = small(5), ranged(4), ranged(6, :scale(1)), shaped(my @g[3]);
    @out.push: (try small(500)) // 'small rejected';
    @out.push: (try ranged(3)) // 'odd rejected';
    @out.join(',');
}

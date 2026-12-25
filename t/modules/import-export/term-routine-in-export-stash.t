use Test;
use lib $*PROGRAM.parent(3).add('lib');

# A `term:<name>` routine that a module binds into its EXPORT stash is found
# by the code of the block that imports it (#24206).
plan 7;

sub with-parameter(:$unused) {
    {
        use TermStashExport;
        sub inner { seven }
        is inner(), 7, 'a sub declared in the importing block reads the term';
        is (1..2).map({ seven + $_ }).join(','), '8,9', 'so does a closure of the block';
        is EVAL('seven'), 7, 'so does an EVAL in the block';

        my @seen;
        sub count-down($n) { @seen.push($n); &_($n - 1) if $n }
        count-down 2;
        is @seen.join(','), '2,1,0', 'a term spelled with a sigil returns the calling routine';
    }
}
with-parameter;

{
    use TermStashExport;
    class Reader { method read { seven } }
    is Reader.new.read, 7, 'a method of a class in the block reads the term';
    my $code = &term:<seven>;
    is $code(), 7, 'the routine is a value under its full name';
}

dies-ok { EVAL 'seven' }, 'the term is not visible outside the importing block';

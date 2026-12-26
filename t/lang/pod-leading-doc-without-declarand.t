use v6;
use Test;

# A `#|` comment with no declaration after it is reported once (#24644).

plan 6;

sub warnings($program) {
    my $proc = run $*EXECUTABLE, '-e', $program, :out, :err;
    $proc.out.slurp(:close);
    $proc.err.slurp(:close)
}

my $worry = 'Missing declarand for leading declarator doc';

ok warnings("#| foo\nsay 1").contains($worry), 'before a statement that declares nothing';
ok warnings("sub f \{ }\n#| foo\nsay 1").contains($worry), 'after a declaration';
ok warnings("say 1; #| foo").contains($worry), 'at the end of the program';
is warnings("#| foo\nsay 1;\n#| bar\nsay 2").comb($worry).elems, 1, 'two of them are one worry';
nok warnings("#| foo\nsub f \{ }").contains($worry), 'not before a declaration';
nok warnings("#| foo\n\nmy class C \{ }").contains($worry), 'nor before one after an empty line';

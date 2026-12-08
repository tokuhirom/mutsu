use Test;

plan 4;

# RAKUDO_POD_DECL_BLOCK_USER_FORMAT keeps the `#|` comments as written:
# chomped, the empty ones dropped, joined by newlines.

my $code = q:to/CODE/;
#|  line 1
#|
#| line 2
sub foo {}
#= line 3
#=
#= line 4
print &foo.WHY.leading.raku, "|", &foo.WHY.trailing.raku;
CODE

sub run-with(%env) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :env(%env);
    $proc.out.slurp(:close)
}

my %plain = %*ENV;
%plain<RAKUDO_POD_DECL_BLOCK_USER_FORMAT>:delete;
is run-with(%plain), '"line 1 line 2"|"line 3 line 4"', 'normalized by default';

my %user = %plain, RAKUDO_POD_DECL_BLOCK_USER_FORMAT => 1;
is run-with(%user), "\" line 1\\nline 2\"|\"line 3 line 4\"",
    'leading keeps its formatting with the variable set';

my %off = %plain, RAKUDO_POD_DECL_BLOCK_USER_FORMAT => 0;
is run-with(%off), '"line 1 line 2"|"line 3 line 4"', 'a false value is off';

my $doc = run $*EXECUTABLE, '--doc', '-e', "#|  a\n#| b\nsub bar \{}\n", :out, :env(%user);
is $doc.out.slurp(:close), "sub bar()\n a\nb\n", '--doc honours the variable too';

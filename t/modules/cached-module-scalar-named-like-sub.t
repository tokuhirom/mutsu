use Test;

# #22183: a `my $user-config` made the source-order term check treat
# `user-config` as a sigilless term, so a module whose cached tree was
# judged (its second load) died "Undeclared routine: user-config".

plan 2;

my $lib = $*PROGRAM.parent.parent.add('lib-cached-scalar-named-like-sub').absolute;
my @cmd = $*EXECUTABLE.absolute, '-I', $lib, '-e', 'use CSNCli; say plugin()';
for 1, 2 -> $n {
    my $p = run |@cmd, :out, :err;
    is $p.out.slurp(:close).trim, '(a)', "load $n imports and runs the module";
}

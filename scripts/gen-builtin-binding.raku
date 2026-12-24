#!/usr/bin/env raku
# Writes the cells of the built-in argument matrix (ADR-23782, D5): every
# routine below called with every argument shape, and what rakudo prints.
# `tests/builtin_binding.rs` runs mutsu against the result.
#
# Run it from the repository root with the rakudo of `.rakudo-version`, after a
# routine or a shape was added here or the release was raised:
#
#   raku scripts/gen-builtin-binding.raku > tests/fixtures/builtin-binding/expected.tsv
#
# One cell per line: group<TAB>expression<TAB>output. A group is one program.

# The shapes an argument can have, as expressions over the prelude's variables.
my @shapes =
    '(3, 1, 2)', '@var', '$list', '$array', '1..3', '$range', 'sigilless',
    '@nested[0]', '$bound', '(3, 1, 2).map({ $_ }).List', '(3, 1, 2).map({ $_ })',
    '%hash', '$hash', 'slip(3, 1, 2)', '@typed', '@native', '$set', '7', '$sublist';

# The calls, with `ARG` where the shape goes. A name alone stands for
# `name(ARG)`, `name(ARG, 9)` and `(ARG).name`.
my @plain = <
    sum max min minmax sort reverse unique squish repeated flat list
    any all one none join cache hash item
>;
# These have no method of the same name.
my @subs-only = <slip set bag mix val>;
my @calls =
    |@plain.map({ $_ => ("$_\(ARG)", "$_\(ARG, 9)", "(ARG).$_") }),
    |@subs-only.map({ $_ => ("$_\(ARG)", "$_\(ARG, 9)") }),
    |<map grep first classify categorize>.map({
        my $code = $_ eq 'map' ?? '{ [$_] }' !! $_ eq 'grep' | 'first' ?? '{ True }' !! '{ .gist }';
        $_ => ("$_\($code, ARG)", "$_\($code, ARG, 9)", "(ARG).$_\($code)")
    }),
    |<head tail skip>.map({ $_ => ("$_\(2, ARG)", "$_\(2, ARG, 9)", "(ARG).$_\(2)") }),
    |<reduce produce>.map({
        $_ => ("$_\(\{ \$^a ~ \$^b }, ARG)", "$_\(\{ \$^a ~ \$^b }, ARG, 9)", "(ARG).$_\(\{ \$^a ~ \$^b })")
    }),
    |<rotor batch>.map({ $_ => ("(ARG).$_\(2)",) }),
    'elems' => ('elems(ARG)', '(ARG).elems'),
    'eager' => ('(ARG).eager',),
    'zip' => ('zip(ARG, (7, 8, 9))',),
    'cross' => ('cross(ARG, (7, 8))',),
    'roundrobin' => ('roundrobin(ARG, (7, 8))',),
    |<push append unshift prepend>.map({
        $_ => ("(my @z = 0; $_\(@z, ARG); @z)", "(my @z = 0; @z.$_\(ARG); @z)")
    }),
    'splice' => ('(my @z = 0, 1; splice(@z, 1, 0, ARG); @z)', '(my @z = 0, 1; @z.splice(1, 0, ARG); @z)'),
    'pair' => ("pair('k', ARG)",),
    'reduction' => ('[+] ARG', '[~] ARG', '[max] ARG', '[|] ARG', '[,] ARG'),
    'infix' => (
        '(ARG) Z (7, 8, 9)', '(ARG) X (7, 8)', '(ARG) cmp (3, 1, 2)', '(ARG) eqv (3, 1, 2)',
        '(3, 1, 2) ~~ (ARG)', '(ARG) (|) (7,)', '3 (elem) (ARG)',
    ),
    'prefix' => ('+(ARG)', '~(ARG)'),
    'subscript' => ('@var[ARG]', '@var[ARG]:p', '%hash{ARG}'),
    'assignment' => ('(my @z = ARG; @z)', '(my ($p, $q) = ARG; [$p, $q])', '[ARG]', '[ARG, 9]'),
    'for' => ('(gather for ARG { take [$_] }).List',);

# Laziness, and a Seq that is read twice. Each is a program of its own, so that
# one that never ends does not hide the others.
my @lazy =
    'head(2, endless).List, $pulled',
    'endless.head(2).List, $pulled',
    'first({ $_ > 2 }, endless), $pulled',
    'endless.first({ $_ > 2 }), $pulled',
    'map({ $_ + 1 }, endless)[^2], $pulled',
    'grep({ $_ %% 2 }, endless)[^2], $pulled',
    'skip(1, endless)[^2], $pulled',
    'endless.skip(1)[^2], $pulled',
    'unique(endless)[^2], $pulled',
    'squish(endless)[^2], $pulled',
    'flat(endless)[^2], $pulled',
    'list(endless)[^2], $pulled',
    'cache(endless)[^2], $pulled',
    'zip(endless, (7, 8)).List, $pulled',
    'endless.rotor(2)[^2], $pulled',
    'endless.batch(2)[^2], $pulled',
    'produce(&[+], endless)[^2], $pulled',
    'max(1..Inf)',
    'min(1..Inf)',
    'elems(endless)',
    'sort(endless)',
    'reverse(endless)',
    'sum(endless)',
    'join("", endless)',
    '(1, 2).map({ $_ }).eager',
    |<sum sort max min reverse unique flat list elems set>.map({
        "(my \$s = (3, 1, 2).map(\{ \$_ }); $_\(\$s); $_\(\$s))"
    });

my %cells;
my @groups;
sub group($name, @expressions) {
    @groups.push: $name;
    %cells{$name} = @expressions.List;
}
for @calls -> (:key($name), :value(@templates)) {
    group $name, [@templates.map: -> $t { |@shapes.map({ $t.subst('ARG', $_) }) }];
}
group "lazy-{.key + 1}", [.value,] for @lazy.pairs;

my $prelude = 'tests/fixtures/builtin-binding/prelude.raku'.IO.slurp;
sub run-group($name) {
    my $source = $prelude ~ %cells{$name}.pairs.map({ "cell {.key}, \{; {.value} };\n" }).join;
    my $proc = Proc::Async.new: $*EXECUTABLE, '-e', $source;
    my $out = '';
    my $err = '';
    $proc.stdout.tap: { $out ~= $_ };
    $proc.stderr.tap: { $err ~= $_ };
    my $done = $proc.start;
    await Promise.anyof($done, Promise.in(60));
    unless $done { $proc.kill(SIGKILL); try await $done }
    my %output = $out.lines.map({ .split("\t", 2).Slip });
    note "$name: $err" if $err && !%output;
    %cells{$name}.pairs.map({ .value => %output{.key} // 'does not end' }).List
}

say "# Built-in argument matrix, rakudo {$*RAKU.compiler.version}.";
say '# Written by scripts/gen-builtin-binding.raku; do not edit.';
my @results = @groups.race(:4degree, :1batch).map({ $_ => run-group($_) });
my %results = @results;
for @groups -> $name {
    say join "\t", $name, .key, .value for %results{$name}.List;
}

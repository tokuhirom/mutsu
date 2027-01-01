use v6;
use Test;

# A file-scope variable of a module that one of the module's subs binds to
# another container: what it was bound to before keeps its own value, in the run
# that compiles the module and in those that load it from the cache (#26029).

my $module = q:to/END/;
    my $n1 = 0; my $b1 := $n1;
    sub other-variable is export { my $z = 5; $b1 := $z; $b1++; "$n1 $b1 $z" }
    my $n2 = 0; my $b2 := $n2;
    sub in-closure is export { my $z = 5; my &k = { $b2 := $z }; k(); $b2++; "$n2 $b2 $z" }
    my $n3 = 0; my $b3 := $n3;
    sub array-element is export { my @e = 1, 2; $b3 := @e[1]; $b3++; "$n3 $b3 @e[]" }
    my $n4 = 0; my $b4 := $n4;
    sub hash-element is export { my %h = a => 4; $b4 := %h<a>; $b4++; "$n4 $b4 %h<a>" }
    my $n5 = 0; my $b5 := $n5;
    sub twice is export { my $y = 5; my $z = 6; $b5 := $y; $b5 := $z; $b5++; "$n5 $b5 $y $z" }
    my $n6 = 0; my $b6 := $n6;
    sub state-variable is export { state $s = 5; $b6 := $s; $b6++; "$n6 $b6 $s" }
    my @n7 = 1, 2; my @b7 := @n7;
    sub whole-array is export { my @z = 5; @b7 := @z; @b7.push(6); "@n7[] @b7[] @z[]" }
    my %n8 = a => 1; my %b8 := %n8;
    sub whole-hash is export { my %z = b => 2; %b8 := %z; %b8<c> = 3; "{%n8.elems} {%b8.elems} {%z.elems}" }
    my $n9 = 0; my $b9 := $n9;
    sub back-again is export { my $z = 5; $b9 := $z; $b9 := $n9; $b9++; "$n9 $b9 $z" }
    my $n10 = 0; my $b10 := $n10;
    sub step is export { $n10++; "$n10 $b10" }
    sub rebind is export { my $z = 5; $b10 := $z; $b10++; "$n10 $b10 $z" }
    END

my @rows =
    'other-variable' => '0 6 6', 'other-variable' => '0 6 6',
    'in-closure' => '0 6 6', 'in-closure' => '0 6 6',
    'array-element' => '0 3 1 3', 'array-element' => '0 3 1 3',
    'hash-element' => '0 5 5', 'twice' => '0 7 5 7', 'twice' => '0 7 5 7',
    'state-variable' => '0 6 6', 'state-variable' => '0 7 7',
    'whole-array' => '1 2 5 6 5 6', 'whole-array' => '1 2 5 6 5 6', 'whole-hash' => '1 2 2',
    'back-again' => '1 1 5', 'back-again' => '2 2 5',
    'step' => '1 1', 'rebind' => '1 6 6', 'step' => '2 6', 'rebind' => '2 6 6', 'step' => '3 6';

my $lib = $*TMPDIR.add("mutsu-module-variable-rebind-$*PID-{(1e9 * rand).Int}");
$lib.mkdir;
LEAVE {
    # rakudo leaves a `.precomp` directory beside the modules.
    sub remove(IO::Path $path) {
        if $path.d { remove($_) for $path.dir; $path.rmdir } else { $path.unlink }
    }
    remove($lib);
}
# The name of a cached module must not meet one of an earlier run.
my $plain = "RebindPlain$*PID";
my $unit = "RebindUnit$*PID";
$lib.add("$plain.rakumod").spurt($module);
$lib.add("$unit.rakumod").spurt("unit module $unit;\n$module");

for $plain, $unit -> $name {
    my $program = "use $name; " ~ @rows.map({ "say {.key}();" }).join(' ');
    for 'compiled', 'from the cache', 'from the cache again' -> $run {
        my $proc = run $*EXECUTABLE, '-I', $lib.absolute, '-e', $program, :out, :err;
        my @got = $proc.out.slurp(:close).lines;
        $proc.err.slurp(:close);
        my @wrong = @rows.kv.map(-> $i, $row {
            "{$row.key}: {@got[$i] // 'nothing'} for {$row.value}" if (@got[$i] // '') ne $row.value
        });
        is @wrong.join("\n"), '', "{$name.substr(0, 11)}, $run";
    }
}

# `$b++` in a sub after another sub has bound `$b`.
{
    my $n = 0;
    my $b := $n;
    sub bind-to(\x) { $b := x }
    sub stepped { my $q = 7; bind-to($q); $b++; "$b $q $n" }
    is stepped(), '8 8 0', 'a step goes to the container a parameter stands for';
    is "$b $n", '8 0', 'and the variable stays bound to it';
}

done-testing;

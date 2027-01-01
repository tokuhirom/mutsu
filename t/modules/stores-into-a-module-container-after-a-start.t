use Test;
use lib $?FILE.IO.parent(2).add('lib-file-scalars');
use SharedContainers;

# A store into a module's container reaches that container, and never the
# program's of its name, before and after the first `start` of the program and
# after a typed variable of the name. The expected values are Rakudo's.

my @a = 1, 2;
my %h = z => 1;
my $keep = { (@a, %h) };

my @expected =
    '[30, 40, 4]a1',
    '[3, 40]a1',
    '[31, 40]a1',
    '[30, 43]a1',
    '[30]a1',
    '[40]a1',
    '[7, 30, 40]a1',
    '[30, 40, 7, 8]a1',
    '[7, 8, 30, 40]a1',
    '[9, 40]a1',
    '[30, 40, 4]a1',
    '[40, 30]a1',
    '[40, 30]a1',
    '[8, 9]a1',
    '[5, 40]a1',
    '[30, 40, [Any, 5]]a1',
    '[30, 40, Any, 5]a1',
    '[30, 40, [Any, 6]]a1',
    '[299, 40]a1',
    '[630, -260]a1',
    '[298, 299]a1',
    '[30, 40, 0, 1, 2, 3, 4, 5, 6, 7, 8, 9]a1',
    '[30, 9, 5]a1',
    '[1, 2, 6, 6]a1',
    '[30, 40]a3',
    '[30, 40]a1 b1',
    '[30, 40]',
    '[30, 40]a1 c4',
    '[30, 40]a1 x${:y(4)}',
    '[30, 40]q1',
    '[30, 40]a7 b8',
    '[30, 40]a1 k$[7]',
    '[30, 40]a1 n3 p4',
    '[30, 40]0100 1100 2100 a299',
    '[30, 40]a1 s9',
    '[30, 40]1${"2" => 3} a1 x$[]',
;

my @packages = SharedContainers, SharedContainers::InPackage, SharedContainers::InOur;
my @stages = "at first", "after a typed one", "after a start";
for @stages.kv -> $at, $stage {
    for @packages -> $package {
        my $name = $package.^name;
        $package.WHO<&typed>() if $at == 1;
        start { 1 }.result if $at == 2;
        for $package.WHO<&subs>().kv -> $i, &sub {
            $package.WHO<&reset>();
            @a = 1, 2;
            %h = z => 1;
            sub();
            is $package.WHO<&shown>() ~ @a.raku ~ %h.raku, @expected[$i] ~ '[1, 2]{:z(1)}', "$name, sub $i, $stage";
        }
    }
}

done-testing;

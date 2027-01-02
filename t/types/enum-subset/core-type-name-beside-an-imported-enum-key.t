use Test;

# `Map` in a module is the type, also where the unit that loads or calls the
# module sees an enum key of that name. A module that imports the key itself
# means the key. The second run reads the modules from the precompilation store.

my @cases = (
    'use EnumKeyMap; use MapTypeUser; say map-of-b(), map-at-load(), $map-name; say Map.raku',
        "Map.new((:b(2)))Map.new((:a(1)))Map\nKeyKind::Map\n",
    'enum Own <Map Bag>; use MapTypeUser; say map-of-b(), map-at-load(), $map-name; say Map.raku',
        "Map.new((:b(2)))Map.new((:a(1)))Map\nOwn::Map\n",
    'use EnumKeyMap; use MapTypeHook; say hooked(), Map.raku',
        "hookedKeyKind::Map\n",
    'use EnumKeyMap; use NativeCall; say Map.raku',
        "KeyKind::Map\n",
    'my class C { use EnumKeyMap; method m { Map.raku } }; use NativeCall; say C.m',
        "KeyKind::Map\n",
    'use EnumKeyMapAround; say EnumKeyMapAround.all',
        "Map.new((:b(2)))|Map.new((:a(1)))|Map|hooked|KeyKind::Map\n",
    'use EnumKeyMap; use EnumKeyMapUser; say key-of-map(), KeyUser.key, $key-at-load',
        "KeyKind::MapKeyKind::MapKeyKind::Map\n",
    'use EnumKeyMapUser; say key-of-map(), KeyUser.key, $key-at-load; say Map.raku',
        "KeyKind::MapKeyKind::MapKeyKind::Map\nMap\n",
);

plan @cases / 2;

for @cases -> $program, $expected {
    my @printed = (^2).map: {
        my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', $program, :out, :err;
        $proc.out.slurp(:close) ~ $proc.err.slurp(:close)
    };
    is-deeply @printed, [$expected xx 2], $program;
}

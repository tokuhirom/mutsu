use Test;
use MONKEY-SEE-NO-EVAL;

# Which methods of a Supply hand its elements on in a container
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 21;

sub shows(Str $code, Str $expected) {
    my $got = '';
    {
        my $*OUT = class {
            method print(*@a) { $got ~= @a.join; True }
            method say(*@a) { $got ~= @a.map(*.gist).join ~ "\n"; True }
            method flush { True }
        }
        try EVAL $code;
        $got ~= 'ERR ' ~ $!.message.lines[0] if $!;
    }
    is $got, $expected, $code.trim;
}

shows Q«my $s = supply { emit $(1,2); emit $(3,4) }; say $s.skip(1).list.raku, $s.skip(0).list.raku, $s.list.raku, $s.wait.raku, $s.max.list.raku, $s.zip(supply { emit 1}).list.raku»,
    "((3, 4),)((1, 2), (3, 4))(\$(1, 2), \$(3, 4))(3, 4)(\$(1, 2), \$(3, 4))(\$(\$(1, 2), 1),)\n";
shows Q«my $s = supply { emit (1,2); emit [3,4]; emit $[5,6] }; say $s.skip(1).list.raku, $s.list.raku, $s.wait.raku, $s.max.list.raku, $s.zip(supply { emit 1; emit 2; emit 3}).list.raku»,
    "([3, 4], [5, 6])((1, 2), [3, 4], \$[5, 6])[5, 6](\$(1, 2), \$[3, 4], \$[5, 6])(\$(\$(1, 2), 1), \$(\$[3, 4], 2), \$(\$[5, 6], 3))\n";
shows Q«my $s = supply { emit {a=>1}; emit ${b=>1} }; say $s.skip(1).list.raku, $s.list.raku, $s.wait.raku, $s.max.list.raku»,
    "(\{:b(1)},)(\{:a(1)}, \$\{:b(1)})\{:b(1)}(\$\{:a(1)}, \$\{:b(1)})\n";
shows Q«my $s = Supply.from-list([1,2],[3,4]); say $s.skip(1).list.raku, $s.list.raku, $s.wait.raku, $s.max.list.raku, $s.start({$_}).map({.list.raku}).list»,
    "([3, 4],)(\$[1, 2], \$[3, 4])[3, 4](\$[1, 2], \$[3, 4])((\$[1, 2],) (\$[3, 4],))\n";
shows Q«my $s = Supplier.new; my @r; $s.Supply.skip(1).tap({ @r.push: .raku }); $s.Supply.max.tap({ @r.push: .raku }); my $p = $s.Supply.Promise; $s.emit($(1,2)); $s.emit($(3,4)); $s.done; say @r, (await $p).raku»,
    "[\$(1, 2) (3, 4) \$(3, 4)](3, 4)\n";
shows Q«my $s = supply { emit (1,2); emit (3,4) }; say $s.zip-latest($s).list.raku, $s.zip($s, :with({ $^a })).list.raku, $s.start({ $_ }).map({ .list.raku }).list»,
    "ERR Too many positionals passed; expected 1 argument but got 2";
shows Q«my $s = supply { emit (3,4) }; say (await $s).raku; say $s.Promise.result.raku; my @r = await $s, $s; say @r.raku; say (await $s, 5.Supply).raku»,
    "(3, 4)\n(3, 4)\n[(3, 4), (3, 4)]\n((3, 4), 5)\n";
shows Q«say (await Supply.from-list(((1,2),3).Seq.reverse)).raku; say (await ((1,2),(3,4)).Supply).raku»,
    "(1, 2)\n\$(3, 4)\n";
shows Q«my $s = Supplier.new; my $p = start { (await $s.Supply).raku }; sleep 0.3; $s.emit((1,2)); $s.done; say await $p»,
    "(1, 2)\n";
shows Q«say ((1,2),3).reverse.Supply.skip(1).list.raku»,
    "((1, 2),)\n";
shows Q«say ((1,2),3).reverse.Supply.wait.raku»,
    "(1, 2)\n";
shows Q«say Supply.from-list(((1,2),3).Seq).max.list.raku»,
    "(\$(1, 2), 3)\n";
shows Q«say Supply.from-list(((1,2),3).hyper.map({ $_ })).list.raku»,
    "(\$(1, 2), 3)\n";
shows Q«say Supply.from-list(((1,2),3).race.map({ $_ })).list.raku»,
    "(\$(1, 2), 3)\n";
shows Q«say ((1,2),3).Supply.max.list.raku, ((1,2),3).Supply.min.list.raku»,
    "(\$(1, 2), 3)(\$(1, 2),)\n";
shows Q«say ((1,2),3).Supply.skip(1).list.raku, ((1,2),(3,4)).Supply.tail(1).list.raku, ((1,2),(3,4)).reverse.Supply.tail(1).list.raku»,
    "(3,)(\$(3, 4),)(\$(1, 2),)\n";
shows Q«say ((1,2),(3,4)).reverse.Supply.skip(1).list.raku, ((1,2),(3,4)).map({$_}).Supply.skip(1).list.raku, ((1,2),(3,4)).Seq.Supply.head(1).list.raku»,
    "((1, 2),)((3, 4),)(\$(1, 2),)\n";

# A promise's result keeps its container; an `await` that finds a promise kept
# by hand, or by a Supply, answers the value alone.
{
    my $p = Supply.from-list(1, [2, 3]).Promise;
    is $p.result.raku ~ (await $p).raku, '$[2, 3][2, 3]', 'the last value of a Supply.Promise';
}
{
    my $p = Supply.from-list(1, [2, 3]).Promise;
    my @w = $p.result;
    is @w.raku, '[[2, 3],]', '.result of a Supply.Promise is one element';
}
{
    my @a = [1, 2], 3;
    my $p = Promise.new;
    $p.keep(@a[0]);
    is $p.result.raku ~ (await $p).raku, '$[1, 2][1, 2]', 'a promise kept by hand';
    $p = Promise.kept(@a[0]);
    is $p.result.raku ~ (await $p).raku, '$[1, 2][1, 2]', 'Promise.kept';
}

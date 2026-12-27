use Test;

# The adverbs of a one-dimensional subscript, over every kind of container.

plan 57;

# A value that gives up no element refuses a `:delete` that names one.
sub refuses(&code, $text, $what) {
    my $said = '';
    {
        my $answer = code();
        $answer.sink if $answer ~~ Failure;
        .sink for $answer.grep(Failure);
        CATCH { default { $said = .message } }
    }
    ok $said.contains($text), $what;
}

{
    my \m = Map.new((a => 1, b => 2));
    refuses { m{*}:delete:kv }, 'from a Map', 'a Map keeps its keys from {*}:delete:kv';
    is m.elems, 2, 'and they are there';
    refuses { m{"a" xx 2}:delete:kv }, 'from a Map', 'a key named twice';
    is m.elems, 2, 'and it is there';
    refuses { m<a>:delete:exists }, 'from a Map', 'a Map refuses :delete:exists';
    is-deeply (m<z>:delete:exists), False, 'but not of a key it lacks';
    is-deeply (m<z>:delete:kv), (), 'nor with :kv';
    is-deeply (m{()}:delete), (), 'an empty slice deletes nothing';
}

{
    my \p = (a => 1);
    refuses { p<a>:delete:exists }, 'from a Pair', 'a Pair refuses :delete:exists';
    is-deeply (p{*}:kv), ("a", 1), 'the * of a Pair is its key';
    is-deeply (p{*}:!k), ("a",), 'with :!k';
    is-deeply p{1}, Nil, 'an Int is a key a Pair lacks';
    is-deeply (1 => 2){1}, 2, 'or has';
}

for (1, 2, 3), (1, 2, 3).Seq.cache, 1 .. 3, (1 .. *).map(* + 0) -> \list {
    my $name = list.^name;
    refuses { list[0]:delete }, 'Can not remove elements', "$name refuses [0]:delete";
    refuses { list[^2]:delete }, 'Can not remove elements', "$name refuses a slice";
    refuses { list[1.7]:delete }, 'Can not remove elements', "$name refuses a Rat index";
    refuses { list[0, 1]:delete:exists }, 'Can not remove elements', "$name refuses :delete:exists";
    refuses { list[0]:delete:kv }, 'Can not remove elements', "$name refuses :delete:kv";
}

refuses { slip(1, 2)[0]:delete:exists }, 'from a Slip', 'a Slip refuses :delete:exists';
is-deeply ((1, 2)[()]:delete), (), 'an empty slice of a List deletes nothing';
is-deeply ((1, 2)[5]:delete:kv), (), 'nor does a place past its end';
is-deeply (set("a"){"z"}:delete:exists), False, 'nor a key a Set lacks';
is-deeply (bag("a"){"z"}:delete:kv), (), 'nor one a Bag lacks';
throws-like { set("a"){"a"}:delete:exists }, X::Assignment::RO, 'a Set refuses :delete:exists';

# Buffers.
{
    my \b = Buf.new(1, 2, 3);
    is-deeply (b[1 .. *]:exists), (True, True), 'an endless range of a Buf stops at its end';
    is-deeply (b[1 .. *]:exists:kv), (1, True, 2, True), 'with :kv';
    is-deeply (b[* - 2 .. * - 1]:exists:p), (1 => True, 2 => True), 'counted from the end';
    is-deeply (b[0, * - 1]:exists), (True, True), 'one of them';
    is-deeply (b[5]:!v), 0, 'a missing byte is 0';
    is-deeply (b[0, 5]:!kv), (0, 1, 5, 0), 'in a slice';
}

# A sigilless variable of an outer scope.
{
    my \x = 5;
    my \p = (a => 1);
    my \i = 0;
    my &kv = { x[i]:kv };
    is-deeply kv(), (0, 5), 'the adverb reads the value of an outer sigilless variable';
    my &v = { p<a>:v };
    is-deeply v(), 1, 'and of a Pair';
}

# Lone values.
is-deeply (5[1 .. *]:exists), (), 'an endless range of an Int';
is-deeply (5[0, * - 1]:exists), (True, True), 'the end of an Int is its start';
is-deeply (5[(0, (1, 2))]:exists), (True, (False, False)), 'nested places of an Int';

# Set, Bag and Mix.
is-deeply (set("a"){*}:exists), (True,), 'the * of a Set names its keys';
is-deeply (bag("a", "a")<a z>:exists:kv), ("a", True), 'a Bag with :exists:kv';
is-deeply (set("a")<a>:exists:p), (a => True), 'a Set with :exists:p';
is-deeply (set("a")<a z>:!v), (True, False), 'a missing key of a Set is False';
is-deeply (bag("a")<a z>:!kv), ("a", 1, "z", 0), 'of a Bag 0';

# Other places.
is-deeply ((1 .. 3)[1.7]:exists:kv), (1.7, True), 'a range is asked at the Int of an index';
is-deeply (Map.new((a => 1))<z>:!v), Nil, 'a missing key of a Map is Nil';

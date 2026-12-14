use Test;

# `.list` / `@$0` on capture values inside grammar actions (#18416): a
# quantified capture is a List of matches, a single capture is a Match whose
# positional captures are its list. The answers must not depend on how the
# Match is held.

plan 25;

grammar Path {
    token TOP { [ '/' <seg> ]+ }
    token seg { ( <[a..z0..9]>+ )+ % '-' }
}

class Joined {
    method TOP($/) { make $<seg>.map(*.made).join('|') }
    method seg($/) {
        my $s = '';
        $s ~= ~$_ for @$0;
        make $s;
    }
}

is Path.parse('/page/abc-def', :actions(Joined)).made, 'page|abcdef',
    'for @$0 over a quantified capture';

class Counted {
    method TOP($/) { make $<seg>.map(*.made).join(',') }
    method seg($/) { make (@$0).elems ~ ':' ~ $0.list.map(~*).join('+') }
}

is Path.parse('/a/b-c-d', :actions(Counted)).made, '1:a,3:b+c+d',
    '@$0 and $0.list agree';

grammar Pair {
    token TOP { (\w+) '=' (\w+) }
}

class Lists {
    method TOP($/) {
        make (
            @$/.map(~*).join(','),
            $/.list.elems,
            $/.list.^name,
            (for @$/ { .Str.uc }).join(','),
        );
    }
}

my $m = Pair.parse('key=val', :actions(Lists));
is $m.made[0], 'key,val', '@$/ on a Match lists its positional captures';
is $m.made[1], 2, '.list.elems on a Match';
is $m.made[2], 'List', '.list on a Match is a List';
is $m.made[3], 'KEY,VAL', 'for @$/ walks the captures';

# Outside an action, on a parsed Match held in a variable.
my $p = Pair.parse('x=y');
is $p.list.map(~*).join(','), 'x,y', '.list on a stored Match';
is (@$p).elems, 2, '@$m on a stored Match';
my @got;
@got.push(~$_) for @$p;
is @got.join(','), 'x,y', 'for @$m on a stored Match';

# An unbound positional capture stays a hole in the list.
grammar Opt { token TOP { (a)? (b) } }
my $o = Opt.parse('b');
is $o.list.elems, 2, 'an unmatched optional capture keeps its slot';
nok $o.list[0].defined, 'the unmatched slot is undefined';
is ~$o.list[1], 'b', 'the matched slot follows it';

# A grammar that declares `list` itself wins over Match's.
grammar Own {
    token TOP { (\w) (\w) }
    method list() { ('own',) }
}
my $own = Own.parse('ab');
is $own.list.join, 'own', "a grammar's own list method answers .list";
is (@$own).join, 'own', "and @\$m";

# A topic loop over a quantified capture still writes through its elements.
{
    "ab" ~~ /(.)+/;
    $_ = "x" for @$0;
    is ~$0, 'x x', 'for @$0 writes back into the capture elements';
    "cd" ~~ /(.)(.)/;
    my @r;
    for @$/ { @r.push(.Str) }
    is @r.join, 'cd', 'for @$/ outside an action';
    my $n = 0;
    $n += .chars for @$0;
    is $n, 0, '@$0 after a match without that capture is empty';
}

# `.list` on plain lists and arrays is the value itself.
my @a = 1, 2, 3;
ok @a.list =:= @a, 'Array.list is the Array itself';
my $l = (4, 5);
ok $l.list =:= $l<>, 'List.list is the List itself';
is $[1, 2].list.raku, '[1, 2]', 'an itemized Array lists as the Array';
is (my Int @t = 1, 2).list.^name, 'Array[Int]', 'a typed Array keeps its type';
my int @n = 1, 2;
is @n.list.^name, 'List', 'a native array lists as a List';
my @s[2] = 7, 8;
is @s.list.join(','), '7,8', 'a shaped array lists its elements';
is (^3).list.^name, 'List', 'a Range lists as a List';

# A wrapped Array.list answers through the wrapper.
my @w = 1, 2;
my $h = Array.^find_method('list').wrap(-> | { 'wrapped' });
is @w.list, 'wrapped', 'a wrapped Array.list runs the wrapper';
$h.restore;

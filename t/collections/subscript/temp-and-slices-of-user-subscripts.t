use Test;

# `temp`, slices and hash coercion of objects with their own subscripts (#26079).

plan 32;

class Held {
    has %.d = a => 1, b => 2;
    method AT-KEY($k) is rw { %!d{$k} }
}
class Row {
    has @.d = 1, 2;
    method AT-POS($i) is rw { @!d[$i] }
}
class Delegating {
    has %.d handles <AT-KEY ASSIGN-KEY EXISTS-KEY> = a => 1;
}
class Plain {
    has %.d = a => 1;
    method AT-KEY($k) { %!d{$k} }
    method ASSIGN-KEY($k, $v) { %!d{$k} = $v }
}

{
    my $o = Held.new;
    { temp $o<a> = 6; is $o<a>, 6, 'temp of an element AT-KEY answers' }
    is $o<a>, 1, '... is restored';
    { temp $o<z> = 6; is $o<z>, 6, 'temp of a missing element' }
    nok $o<z>.defined, '... is undefined again';
    { let $o<a> = 6; Nil }
    is $o<a>, 1, 'let restores after an unsuccessful block';
    { let $o<a> = 6; True }
    is $o<a>, 6, '... and keeps after a successful one';

    my $r = Row.new;
    { temp $r[1] += 6; is $r[1], 8, 'temp with += of an element AT-POS answers' }
    is $r[1], 2, '... is restored';

    my $g = Delegating.new;
    { temp $g<a> = 6; is $g<a>, 6, 'temp of an element of a delegate' }
    is $g<a>, 1, '... is restored';

    my $p = Plain.new;
    throws-like { temp $p<a> = 6 }, Exception, message => /"Can only use 'temp' on a container"/,
        'temp of an AT-KEY that answers a value is refused';
    is $p<a>, 1, '... and nothing is stored';
}

{
    my @log;
    class Stored is Hash { method AT-KEY($k) { @log.push($k); callsame } }
    my $o = Stored.new;
    $o<a b c> = 1, 2, 3;
    is $o{*}.sort, (1, 2, 3), '{*} of a Hash subclass with its own AT-KEY';
    is @log.sort, <a b c>, '... which is asked for each key';
    @log = ();
    is $o<a>:k, 'a', ':k';
    is $o<a z>:k, ('a',), ':k of a slice';
    is $o<a>:k:delete, 'a', ':k:delete';
    is $o.elems, 2, '... deletes the element';
    is $o<b c>:delete, (2, 3), ':delete of a slice answers the values';
    is $o.elems, 0, '... and deletes them';
    is @log.elems, 0, 'none of them asks AT-KEY';
}

{
    my @log;
    class Logged {
        has %.d = a => 1;
        method AT-KEY($k) { @log.push("AT $k"); %!d{$k} }
        method EXISTS-KEY($k) { @log.push("EX $k"); %!d{$k}:exists }
        method keys { %!d.keys }
    }
    my $o = Logged.new;
    is $o<a>:k, 'a', ':k of an object';
    is $o{}:k, ('a',), '{}:k of an object';
    is @log, ('EX a', 'EX a'), '... ask only EXISTS-KEY';
}

{
    class Listed { method list { (a => 1, b => 2) } }
    my $l = Listed.new;
    is-deeply $l.hash, { a => 1, b => 2 }, '.hash of an object with a list of pairs';
    is-deeply $l.Hash, { a => 1, b => 2 }, '.Hash of it';
    is (%$l).elems, 2, '%$object';

    class Iterated { method iterator { (a => 1,).iterator } }
    is-deeply Iterated.new.Hash, { a => 1 }, '.Hash of an object with an iterator';

    class OwnHash { method hash { %(x => 1) } }
    is-deeply OwnHash.new.Hash, { x => 1 }, '.Hash asks the own hash method';

    class Point { has $.x }
    my $p = Point.new(x => 1);
    for '%$object' => { %$p }, '%(...)' => { %($p) }, '.Hash' => { $p.Hash } {
        throws-like .value, X::Hash::Store::OddNumber, message => /'Only saw: Point.new(x => 1)'/,
            "{.key} of an object that lists nothing shows its .raku";
    }
}

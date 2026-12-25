use Test;

# `is TYPE` on an attribute: which names are types, and how the declared
# container takes its values (#23748).

plan 44;

{
    my class A {
        has @.b is buf8;
        method set { @!b = 3, 4, 5 }
        method grow { @!b[1] = 9; @!b.push(7); self }
    }
    is-deeply A.new.b, buf8.new, 'an `is buf8` attribute starts as an empty buffer';
    my $a = A.new(b => (1, 2));
    is-deeply $a.b, buf8.new(1, 2), '`.new` stores a list into it';
    $a.set;
    is-deeply $a.b, buf8.new(3, 4, 5), 'so does an assignment in a method';
    is-deeply A.new.grow.b, buf8.new(0, 9, 7), 'elements can be written and pushed';
    is-deeply A.new(b => 6).b, buf8.new(6), 'a single value is one element';
    my $source = buf8.new(1, 2);
    my $copy = A.new(b => $source);
    $source[0] = 9;
    is-deeply $copy.b, buf8.new(1, 2), 'a buffer given to `.new` is copied';
    is-deeply $a.clone(b => (4, 5)).b, buf8.new(4, 5), '`.clone` stores a list';
}

{
    my class A { has @.w is buf16; has @.i is blob8; has @.u is utf8; has %.odd is buf8 }
    my $a = A.new(w => (70000, 2), i => (1, 2), u => (65, 66));
    is-deeply $a.w, buf16.new(4464, 2), 'an `is buf16` attribute holds 16-bit elements';
    is-deeply $a.i, blob8.new(1, 2), 'an `is blob8` attribute';
    is $a.u.^name, 'utf8', 'an `is utf8` attribute';
    is $a.u.decode, 'AB', '... holds its bytes';
    is $a.odd.elems, 0, 'the trait works on a `%` attribute too';
}

{
    my class A { has @.b is buf8 is rw }
    my $a = A.new;
    $a.b = 7, 8;
    is-deeply $a.b, buf8.new(7, 8), 'another trait may follow, and `rw` assigns a list';
}

{
    my role R { has @.b is buf8 }
    my class A does R { method set { @!b = 5 } }
    my $a = A.new;
    $a.set;
    is-deeply $a.b, buf8.new(5), 'an attribute a role declares';
}

{
    my class A { has @.b is buf8; submethod BUILD(:@!b) { } }
    is-deeply A.new(b => (4, 5)).b, buf8.new(4, 5), 'an attributive parameter stores a list';
    my class T { has @.b is buf8; submethod TWEAK { @!b := buf8.new(1, 2) unless @!b } }
    is-deeply T.new.b, buf8.new(1, 2), 'TWEAK can bind the attribute';
}

throws-like 'class { has @.b is buf8 = 1, 2 }', X::Comp::NYI,
    'a default on an `is buf8` attribute is refused';
throws-like 'class { has @.b is nosuch }', X::Comp::Trait::Unknown,
    'a name that is no type stays an unknown trait';

{
    my class A { has %.h is Map:D; has @.l is List:U }
    is A.new.h.^name, 'Map', 'a smiley on the container type is accepted';
    is A.new.l.^name, 'List', '... whichever it is';
}

{
    my class lower is Array { }
    my class A { has @.b is lower }
    is-deeply A.new(b => (1, 2)).b.List, (1, 2), 'a lowercase class is a container type';
}

# A class with a STORE of its own.
{
    my @seen;
    my class Lines does Positional {
        has @.items;
        method STORE(\values, *%named) {
            @seen.push: (values.List, %named<INITIALIZE>:exists);
            @!items = values.list;
            self
        }
        method AT-POS($i) { @!items[$i] }
    }
    my class A { has @.b is Lines; method set { @!b = 7, 8 } }
    my $a = A.new(b => (1, 2));
    is $a.b[1], 2, "`.new` goes through the container's STORE";
    is $a.b.^name, 'Lines', '... and the attribute is that container';
    is-deeply @seen[0], ((1, 2), True), 'STORE is told that it initializes';
    $a.set;
    is $a.b[1], 8, 'a later assignment goes through STORE';
    is-deeply @seen[1], ((7, 8), False), '... which is not told so';

    my class B { has @.b is Lines; submethod BUILD(:@!b) { } }
    is B.new(b => (3, 4)).b[1], 4, 'an attributive parameter goes through STORE';
}

{
    my $stored = 0;
    my class L is Array { method STORE(\v, *%n) { $stored++; callsame } }
    my class M is Hash { method STORE(\v, *%n) { $stored++; callsame } }
    my class A { has @.l is L; has %.m is M }
    my $a = A.new(l => (1, 2), m => { a => 1 });
    is $stored, 2, 'a subclass of Array or Hash has its STORE called';
    is $a.l[1], 2, 'the Array subclass holds the elements';
    is $a.m<a>, 1, 'the Hash subclass holds the pairs';
    my @l is L = 3, 4;
    is @l.elems, 2, '`callsame` in the STORE of an Array subclass stores the elements';
    is @l[1], 4, '... in order';
}

{
    my class Fixed does Positional { has @.i }
    my class A { has @.b is Fixed }
    throws-like { A.new(b => (1, 2)) }, X::Assignment::RO,
        'a container class with no STORE is immutable';
}

# Class-level attributes.
{
    my class A { my @.b is buf8; my %.h is BagHash; my @.l is List = 1, 2 }
    A.b.push(3);
    A.h<a>++;
    is-deeply A.b, buf8.new(3), '`my @.b is buf8`';
    is A.h.^name, 'BagHash', '`my %.h is BagHash`';
    is-deeply A.l, (1, 2), '`my @.l is List = 1, 2`';
}

{
    my class A { has $.b is Buf; has $.i is Int = 3 }
    is-deeply A.new.b, Buf, 'a scalar attribute whose container is a type starts as it';
    is-deeply A.new.i, Int, '... an initializer or not';
    my class B { has $.b is buf8 }
    is B.new.b.^name, 'Buf[uint8]', '`has $.b is buf8` names a type too';
}

# STORE of the buffers themselves.
throws-like { Blob.new(1, 2).STORE((3,)) }, X::Assignment::RO,
    message => 'Cannot modify an immutable Blob (Blob:0x<01 02>)', 'Blob.STORE is refused';
is-deeply Blob.new(1).STORE((3, 4), :INITIALIZE), Blob.new(1, 3, 4),
    '... but for an initialization';
throws-like { buf8.new(1).STORE(1, 2) }, X::Multi::NoMatch, 'Buf.STORE takes one argument';
throws-like { buf8.STORE(1) }, X::Multi::NoMatch, '... and a defined invocant';

# A lowercase type of the unit with an argument is the trait of that name.
{
    my @seen;
    my role noted { has $.noted is rw }
    multi trait_mod:<is>(Attribute:D $a, noted, $value) { @seen.push: $a.name => $value }
    my class T {
        has @.b is noted('b');
        has %.h is noted<h>;
    }
    is-deeply @seen.List, ('@!b' => 'b', '%!h' => 'h'), 'a trait named as a lowercase role';
}

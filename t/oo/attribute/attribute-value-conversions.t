use Test;

# A value that reaches an attribute is converted and checked by the attribute's
# declared type, whichever way it gets there (#23338).

sub refused(&code, $message, $desc) {
    throws-like &code, Exception, message => $message, $desc;
}

# Object-hash keys.
{
    my class C { has %.h{Int}; method assign($v) { %!h = $v; self } }
    my class B { has %.h{Int}; submethod BUILD(:%!h) { } }
    my $key = /"parameter 'key'; expected Int but got Str"/;
    refused { C.new(h => {1 => 2}) }, $key, 'a constructor argument';
    refused { C.new.assign({1 => 2}) }, $key, 'an assignment';
    refused { B.new(h => {1 => 2}) }, $key, 'an attributive parameter';
    refused { C.new.clone(h => {1 => 2}) }, $key, 'a clone';
    is-deeply C.new(h => (1 => 2, 3 => 4)).h.keys.sort.List, (1, 3), 'Int keys are kept';
    my class D { has %.h{Int()} }
    is-deeply D.new(h => {5 => 6}).h.keys.List, (5,), 'a coercion type converts the keys';
}

# A Set, Bag or Mix gives a % attribute its pairs.
{
    my class C { has %.h; has Int %.i; has %.b is Bag }
    is-deeply C.new(h => bag(<a a>)).h, {a => 2}, 'a Bag';
    is-deeply C.new(h => set(<a>)).h, {a => True}, 'a Set';
    isa-ok C.new(h => BagHash.new('a')).h, Hash, 'a BagHash';
    is C.new(i => bag(<a>)).i.of, Int, 'with an element type';
    isa-ok C.new(b => bag(<a>)).b, Bag, 'an `is Bag` attribute keeps it';
}

# Elements of a coercion type.
{
    my class C { has Str() @.a; has Str() %.h; method assign(@v) { @!a = @v; self } }
    is-deeply C.new(a => (1, 2)).a.List, ('1', '2'), 'array elements are converted';
    is-deeply C.new.assign([1, 2]).a.List, ('1', '2'), 'in an assignment';
    is C.new(h => {a => 1}).h<a>.raku, '"1"', 'and hash values';
    my class P { has $.v; method COERCE($v) { self.new(:$v) } }
    my class Q { has P() @.p }
    is-deeply Q.new(p => (1, 2)).p.map(*.v).List, (1, 2), 'by a COERCE method';
    my class R { has Str() @.a is rw; has %.h{Int} is rw; has Str %.k{Int} }
    my $r = R.new;
    $r.a = 1, 2;
    is-deeply $r.a.List, ('1', '2'), 'in an assignment through the accessor';
    $r.h = (3 => 4);
    is-deeply $r.h.keys.List, (3,), 'which keeps the keys of a pair';
    refused { $r.h = {3 => 4} }, /"expected Int but got Str"/, 'and checks those of a hash';
    is-deeply R.new(k => (1 => 'a',)).k.pairs.List, (1 => 'a',), 'a typed object hash takes pairs';
}

# An initializer when `bless` is called.
{
    my class C { has Int() $.f = "5"; method new { self.bless } }
    is-deeply C.new.f, 5, 'bless coerces an initializer';
    my $undefined = Int;
    my class D { has Int:D $.f = $undefined; method new { self.bless } }
    refused { D.new }, /'expected Int:D but got Int'/, 'and refuses an undefined one';
}

# Native attributes.
{
    my $three-hundred = 300;
    my class W { has int8 $.f = $three-hundred }
    my class L { has int8 $.f = 300 }
    my class B { has int8 $.f = $three-hundred; submethod BUILD { } }
    my class N { has int8 $.f = $three-hundred; method new { self.bless } }
    is W.new.f, 44, 'an initializer wraps';
    is L.new.f, 44, 'a literal one';
    is B.new.f, 44, 'after BUILD';
    is N.new.f, 44, 'in bless';
    is W.new(f => 301).f, 45, 'an argument wraps';

    my class S { has str $.s; has int $.i; has num $.n }
    my class T { has str $.s; has int $.i; has num $.n; submethod TWEAK { } }
    my class A { has int $.i; submethod BUILD(:$!i) { } }
    for S, T -> \type {
        my $name = type.^name;
        refused { type.new(s => 301) }, /'cannot unbox to a native string: P6opaque, Int'/, "$name: an Int for a str";
        refused { type.new(i => "3") }, /'cannot unbox to a native integer: P6opaque, Str'/, "$name: a Str for an int";
        refused { type.new(i => 3.5) }, /'cannot unbox to a native integer: P6opaque, Rat'/, "$name: a Rat for an int";
        refused { type.new(n => 3) }, /'cannot unbox to a native number: P6opaque, Int'/, "$name: an Int for a num";
        refused { type.new(i => Int) }, /'Cannot unbox a type object (Int)'/, "$name: a type object";
        refused { type.new(i => Nil) }, /'Cannot unbox a type object (Nil)'/, "$name: Nil";
        refused { type.new(i => 2 ** 70) }, /'Cannot unbox 71 bit wide bigint'/, "$name: too wide";
        is-deeply type.new(i => True).i, 1, "$name: a Bool is its number";
        is-deeply type.new(i => <3>).i, 3, "$name: so is an allomorph";
        is-deeply type.new(s => <3>).s, '3', "$name: or its string";
    }
    refused { A.new(i => "3") }, /'cannot unbox to a native integer'/, 'an attributive parameter';
    my $string = "a";
    my class I { has int $.i = $string }
    refused { I.new }, /'cannot unbox to a native integer'/, 'an initializer';
}

# A class with the name of a core type.
{
    my $wrong = "a";
    my class Set { has Int $.f = $wrong; submethod BUILD { $!f = 3 } }
    is Set.new.f, 3, 'BUILD wins over the initializer';
    my class Bag { has $.x; submethod BUILD(:$x) { $!x = $x + 1 } }
    is Bag.new(x => 3).x, 4, 'and takes the named arguments';
}

# A Nil default binds no @ or & parameter.
{
    sub plain(@x = Nil) { }
    sub named(:@x = Nil) { }
    sub renamed(:h(@x) = Nil) { }
    sub code(:&x = Nil) { }
    refused { plain }, /'expected Positional but got Nil'/, 'a positional parameter';
    refused { named }, /'expected Positional but got Nil'/, 'a named one';
    refused { renamed }, /'expected Positional but got Nil'/, 'a renamed one';
    refused { code }, /'expected Callable but got Nil'/, 'a & one';
    sub inner(:h(:g(@x)) = Nil) { }
    sub renamed-code(:h(&x) = 3) { }
    sub renamed-hash(:h(%x) = 3) { }
    sub omitted(:h(&x), :i(@y), :j(%z)) { @y.elems + %z.elems }
    refused { inner }, /'expected Positional but got Nil'/, 'a name renamed twice';
    refused { renamed-code }, /'expected Callable but got Int'/, 'an Int for a renamed & one';
    refused { renamed-hash }, /'expected Associative but got Int'/, 'or a % one';
    is omitted, 0, 'an omitted one is empty';
}

# An alias of a native type starts at zero, and unboxes like the type.
{
    my constant Alias = int64;
    my class Aliased { has Alias $.i }
    is Aliased.new.i, 0, 'an attribute of an aliased native type starts at zero';
    is Aliased.bless.i, 0, 'and through bless';
    my class WithBuild { has Alias $.i; submethod BUILD { } }
    is WithBuild.new.i, 0, 'and in a class with a BUILD';
    is Aliased.new(i => 3).i, 3, 'it takes an integer';
    dies-ok { Aliased.new(i => Int) }, 'and refuses a type object';
}

# An assignment through an accessor converts as one inside the class does.
{
    my class Coerces { has Int() $.any is rw; has Int(Str) $.text is rw }
    my $c = Coerces.new;
    $c.any = "5";
    isa-ok $c.any, Int, 'an accessor of a coercion type converts';
    $c.text = "6";
    isa-ok $c.text, Int, 'and one with a source type';
    $c.any = "abc";
    isa-ok $c.any, Failure, 'a failed conversion is stored as a Failure';
    $c.any.so;
}

# The container a conversion makes keeps the attribute's `is default` value.
{
    my class Defaults {
        has %.keyed{Int} is rw is default(42) = 1 => 5;
        has Int() @.list is default(43) = "1", "2";
        method missing { %!keyed{7} }
    }
    my $d = Defaults.new;
    is $d.keyed{1}, 5, 'an object-hash attribute holds its initializer';
    is $d.keyed{7}, 42, 'and its default for another key';
    is $d.missing, 42, 'inside the class too';
    $d.keyed{8}++;
    is $d.keyed{8}, 43, 'an increment starts at the default';
    is Defaults.new(keyed => {}).keyed{1}, 42, 'as with a hash given to .new';
    is $d.list[7], 43, 'an array with converted elements has its default';
}

done-testing;

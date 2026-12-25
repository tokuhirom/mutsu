use Test;

# `WALK` on built-in types, and `.name` / `.default` of arrays and hashes.
# Each row is a program and everything it prints, the errors included.

my @rows =
    ｢say Int.WALK("nosuch").elems; say Int.WALK(:name<nosuch>).elems｣
        => ｢0
0
｣,
    ｢say 5.WALK(:name<gist>).elems; say 5.WALK(:name<Str>).elems; say "a".WALK(:name<Str>).elems;say (1,).WALK(:name<Str>).elems; say 5.WALK(:name<so>).elems;say 5.WALK(:name<new>).elems; say 5.WALK(:name<Int>).elems｣
        => ｢2
2
2
2
1
2
3
｣,
    ｢class A { method Str { "a" } }; say A.new.WALK(:name<Str>).elems｣
        => ｢2
｣,
    ｢class A { method foo { "a" } }; class B is A { method foo { "b" } }; say B.new.WALK(:name<foo>)(); say B.WALK(:name<foo>)()｣
        => ｢(b a)
(b a)
｣,
    ｢class A { method foo { "a" } }; class B is A { method foo { "b" } }; say B.new.WALK(:name<foo>).map(*.package.^name)｣
        => ｢(B A)
｣,
    ｢say Grammar.WALK(:name<parse>).elems｣
        => ｢1
｣,
    ｢class L is Array {}; say L.new(1).name; say L.default｣
        => ｢element
Cannot look up attributes in a L type object. Did you forget a '.new'?
  in block <unit> at -e line 1

｣,
    ｢class H is Hash {}; say H.name｣
        => ｢Invocant of method 'name' must be an object instance of type 'Hash',
not a type object of type 'H'. Did you forget a '.new'?
  in block <unit> at -e line 1

｣,
    ｢class H is Hash {}; say H.default｣
        => ｢Invocant of method 'default' must be an object instance of type 'Hash',
not a type object of type 'H'. Did you forget a '.new'?
  in block <unit> at -e line 1

｣,
    ｢class H is Hash { }; my H $h .= new; say $h.name; say H.new.default; say H.new.of｣
        => ｢element
(Any)
(Mu)
｣,
    ｢my %h; say %h.name; say [1].name; my @a; say @a.name; my $x=[1]; say $x.name;sub f(@b){@b.name}; say f([2]); say f(@a)｣
        => ｢%h
element
@a
element
element
@a
｣,
    ｢say Hash.default｣
        => ｢Invocant of method 'default' must be an object instance of type 'Hash',
not a type object of type 'Hash'. Did you forget a '.new'?
  in block <unit> at -e line 1

｣,
    ｢say Array.default｣
        => ｢Cannot look up attributes in a Array type object. Did you forget a '.new'?
  in block <unit> at -e line 1

｣,
    ｢say Hash.name｣
        => ｢Invocant of method 'name' must be an object instance of type 'Hash',
not a type object of type 'Hash'. Did you forget a '.new'?
  in block <unit> at -e line 1

｣,
    ｢say Array.name｣
        => ｢Cannot look up attributes in a Array type object. Did you forget a '.new'?
  in block <unit> at -e line 1

｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close), .value, .key;
}

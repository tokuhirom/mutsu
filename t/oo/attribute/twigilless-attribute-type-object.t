use Test;

# A twigil-less attribute (`has $a`) of an object made by `bless`, and of a type object.
# Each row is a program and everything it prints, the errors included.

my @rows =
    ｢class A { has $a = 1; method m { $a } }; say A.m｣
        => ｢Cannot look up attributes in a A type object. Did you forget a '.new'?
  in method m at -e line 1
  in block <unit> at -e line 1

｣,
    ｢class A { has $a = 1; method m { $a = 3 } }; say A.m｣
        => ｢Cannot look up attributes in a A type object. Did you forget a '.new'?
  in method m at -e line 1
  in block <unit> at -e line 1

｣,
    ｢class A { has @a = 1; method m { @a } }; say A.m｣
        => ｢Cannot look up attributes in a A type object. Did you forget a '.new'?
  in method m at -e line 1
  in block <unit> at -e line 1

｣,
    ｢class A { has %h = a => 1; method m { %h<a> } }; say A.new.m; say A.m｣
        => ｢1
Cannot look up attributes in a A type object. Did you forget a '.new'?
  in method m at -e line 1
  in block <unit> at -e line 1

｣,
    ｢class A { has $a = 1; method m { my $a = 5; $a }; method n($a) { $a } }; say A.m; say A.n(3)｣
        => ｢5
3
｣,
    ｢my $a = 9; class A { has $b = 1; method m { $a } }; say A.m｣
        => ｢9
｣,
    ｢class A { has $a = 1; method m { try { $a }; say $!.message; 4 } }; for ^3 { say A.m }｣
        => ｢Cannot look up attributes in a A type object. Did you forget a '.new'?
4
Cannot look up attributes in a A type object. Did you forget a '.new'?
4
Cannot look up attributes in a A type object. Did you forget a '.new'?
4
｣,
    ｢class A { has $a = 1; method m { my &c = { $a }; c() } }; say A.new.m; say A.m｣
        => ｢1
Cannot look up attributes in a A type object. Did you forget a '.new'?
  in method m at -e line 1
  in block <unit> at -e line 1

｣,
    ｢class A { has $a = 1; method new { self.bless }; method m { $a } }; say A.new.m｣
        => ｢1
｣,
    ｢class A { has $a; submethod BUILD { $a = 7 }; method m { $a } }; say A.new.m; say A.bless.m｣
        => ｢7
7
｣,
    ｢class A { has @a; has %h; method k { self.bless }; method m { @a.push(3); %h<x> = 1; (@a, %h).raku } }; say A.k.m; say A.bless.m｣
        => ｢([3], {:x(1)})
([3], {:x(1)})
｣,
    ｢class A { has $a = 1; method m { $a } }; class B is A { has $b = 2; method n { $b } }; say B.bless.m; say B.bless.n; say B.new.m｣
        => ｢1
2
1
｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close), .value, .key;
}

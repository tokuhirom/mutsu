use Test;

# `.raku` of a `$`-held infinite `Seq.new($lazy-iterator)` keeps the `$(...)`
# itemization wrapper (#21614).

plan 5;

my class E does Iterator {
    has $.n = 0;
    method pull-one { $!n++ }
    method is-lazy { True }
}

my $s = Seq.new(E.new);
is $s.raku.substr(0, 8), '$((0, 1,', 'a $-held lazy Seq.new renders itemized';

my \t = Seq.new(E.new);
is t.raku.substr(0, 8), '(0, 1, 2', 'a sigilless one does not';

my %h;
%h<k> = Seq.new(E.new);
is %h<k>.raku.substr(0, 8), '$((0, 1,', 'a hash element holds it itemized';

my $m = Seq.new(E.new);
is $m.map(* + 1).head(2).raku, '(1, 2).Seq', 'mapping over it is unaffected';

my $r = (1..*).map(* + 0);
is $r.raku.substr(0, 8), '$((1, 2,', 'a $-held map Seq still renders itemized';

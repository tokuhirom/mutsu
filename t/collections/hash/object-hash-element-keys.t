use Test;

# Keys of an object hash that come out of a routine, and object hashes held by
# an object hash.

plan 12;

{
    my %h{Rat};
    sub same($x) { $x }
    my $v = 1.5;
    %h{same($v)} = 2;
    is %h{1.5}, 2, 'a Rat a routine handed back is found by its value';
    is %h.elems, 1, '... under one key';
    %h{1.5} = 3;
    is %h.elems, 1, '... which a literal reuses';
    is-deeply %h.keys.List, (1.5,), '... and which is the number';
}
{
    my %h{Date};
    my &same = -> $x { $x };
    my $d = Date.new('2026-12-25');
    %h{same($d)} = 1;
    is %h{Date.new('2026-12-25')}, 1, 'a Date from a block';
}
{
    my $v = 1.5;
    my &same = -> $x { $x };
    my %want := :{};
    %want{1.5} = [1.5];
    ok $v.classify(&same) eqv %want, 'classify files under the same key';
}

my %inner{Int};
%inner{3} = 1;
my %middle{Int};
%middle{2} = %inner;
my %outer{Int};
%outer{1} = %middle;
is %inner.raku, '(my Any %{Int} = 3 => 1)', 'an object hash';
is %middle.raku, '(my Any %{Int} = 2 => $(my Any %{Int} = 3 => 1))', '... held by another';
is %outer.raku, '(my Any %{Int} = 1 => $(my Any %{Int} = 2 => $(my Any %{Int} = 3 => 1)))',
    '... two levels down';
my @held;
@held[0] = %middle;
is @held.raku, '[(my Any %{Int} = 2 => $(my Any %{Int} = 3 => 1)),]', '... in an array';
my %plain{Int};
%plain{2} = { a => 1 };
is %plain.raku, '(my Any %{Int} = 2 => ${:a(1)})', 'a plain hash';
is (189, 380).classify(*.comb.List).raku.EVAL.raku, (189, 380).classify(*.comb.List).raku,
    'classify by paths goes through .raku and back';

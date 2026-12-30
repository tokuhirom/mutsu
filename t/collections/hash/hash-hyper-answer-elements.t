use Test;

# The hash a hyper operator or method answers has containers for its elements,
# and a Bag is one item for `.push` and `.append`.

plan 16;

my %h = a => 1;
is (!«%h).raku, '{:a(Bool::False)}', 'a prefix';
is (%h »==» 1).raku, '{:a(Bool::True)}', 'an infix with a value';
is (1 «==« %h).raku, '{:a(Bool::True)}', '... on the left';
is (%h »==» %h).raku, '{:a(Bool::True)}', 'an infix with a hash';
is %h».defined.raku, '{:a(Bool::True)}', 'a method';
is %h».&{ True }.raku, '{:a(Bool::True)}', 'a block';
{
    my &f = { $^a == $^b };
    is (%h »[&f]» 1).raku, '{:a(Bool::True)}', 'a function as an infix';
}
{
    my $r = %h».defined;
    $r<a> = 5;
    is-deeply $r, {a => 5}, 'the element can be assigned';
    nok (!«%h)<a>, 'the value is a plain Bool to a reader';
}
{
    my $m = Map.new((a => 1));
    is $m».defined.raku, 'Map.new((:a))', 'a Map has no containers: a method';
    is (!«$m).raku, 'Map.new((:!a))', '... a prefix';
}
{
    my %k;
    my $warned = '';
    {
        %k.append(Bag.new('a'));
        CONTROL { when CX::Warn { $warned = .message; .resume } }
    }
    is $warned, 'Trailing item in Hash.append', 'a Bag is one item of .append';
    is %k.elems, 0, '... which is left out';
    {
        %k.push(Set.new('a'));
        CONTROL { when CX::Warn { $warned = .message; .resume } }
    }
    is $warned, 'Trailing item in Hash.push', 'a Set is one item of .push';
    %k.push(Bag.new('a').pairs);
    is-deeply %k, {a => 1}, 'its pairs are pushed';
    %k.append({b => 2});
    is-deeply %k, {a => 1, b => 2}, 'and so are the pairs of a hash';
}

use Test;

# A typed `%` / `@` attribute checks its elements on every construction.
# Its element type (with the smiley reattached) is joined once per class
# shape, and the error still names the attribute.

plan 8;

role Node { }
class N does Node {
    has Node %.children;
    has Str:D @.tags;
}

my $leaf = N.new;
my $ok = 0;
for ^30 {
    my $n = N.new(children => %(a => $leaf, b => $leaf), tags => <x y>);
    $ok++ if $n.children.elems == 2 && $n.tags.elems == 2;
}
is $ok, 30, 'repeated constructions keep the typed containers';
is N.new(children => %(a => $leaf)).children.of.^name, 'Node', 'the hash keeps its element type';
is N.new(tags => <x>).tags.of.^name, 'Str:D', 'the array keeps its element type with its smiley';

throws-like { N.new(children => %(a => 42)) }, X::TypeCheck::Assignment,
    'a wrong element type fails';
throws-like { N.new(children => %(a => 42)) }, X::TypeCheck::Assignment,
    message => /'%!children'/, 'the failure names the hash attribute';
throws-like { N.new(tags => (Str,)) }, X::TypeCheck::Assignment,
    message => /'@!tags'/, 'the :D smiley rejects a type object element';

my %src = a => $leaf;
my $n = N.new(children => %src);
%src<b> = $leaf;
is $n.children.elems, 1, 'the attribute holds a copy of the passed hash';
ok $n.children<a> === $leaf, 'the copy holds the same element';

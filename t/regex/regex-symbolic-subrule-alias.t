use Test;

# A sigil alias over a symbolic subrule call (`$<v>=<::(EXPR)>`) names the
# called rule's own Match, nested captures included, as `$<v>=<rule>` does.
# It used to name only the matched span.

plan 7;

grammar G {
    token lit  { $<value>=<::("Acc")> }
    token dyn  { $<value>=<::($*RULE)> }
    token pick { $<name>=<.word> ':' {} $<value>=<::($<name>)> }
    token word { \w+ }
    token Acc  { <item>+ % ',' }
    token item { \d+ }
}

my $m = G.parse('1,2', :rule<lit>);
is ~$m<value><item>[1], '2', 'a written-out name: the alias keeps nested captures';
ok $m<Acc>.defined, 'and the call is still filed under its rule name';

my $*RULE = 'Acc';
my $d = G.parse('3,4', :rule<dyn>);
is ~$d<value><item>[0], '3', 'a computed name: the alias keeps nested captures';
nok $d<Acc>.defined, 'a computed call files nothing under the rule name';
is $d.keys.sort.join(','), 'value', 'and leaves no hidden entry behind';

my $p = G.parse('Acc:5,6', :rule<pick>);
is ~$p<value>, '5,6', 'a name read from an earlier capture';
is $p<value><item>.elems, 2, 'with its nested captures';

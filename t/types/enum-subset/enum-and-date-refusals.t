use Test;

# Values and declarations the built-in types refuse (#24299).

plan 17;

enum G (p => "q", five => "5");
throws-like { +p }, X::Str::Numeric, '+ of an enum value that is text';
throws-like { -p }, X::Str::Numeric, '- of an enum value that is text';
is +five, 5, '+ of an enum value whose text is a number';
is -five, -5, '- of an enum value whose text is a number';

throws-like { "abc".exp(1).sink }, X::Str::Numeric, 'exp on text that is no number';
throws-like { 2.exp("abc").sink }, X::Str::Numeric, 'exp with such a base';
is "2".exp("3"), 9, 'exp of numeric text';

my $date = Date.new(2020, 1, 1);
dies-ok { DateTime.new($date) }, 'DateTime.new takes no positional Date';
is DateTime.new(:$date), '2020-01-01T00:00:00Z', 'DateTime.new(:date)';
dies-ok { $date.later(days => 1.5) }, 'a Date moves by whole days';
dies-ok { $date.later(months => "2") }, 'a Date moves by an Int';
dies-ok { $date.earlier(weeks => 1e0) }, 'not by a Num';
is $date.later(days => True), '2020-01-02', 'a Bool is an Int';
is DateTime.new(:$date).later(days => 1.5), '2020-01-02T00:00:00Z', 'a DateTime truncates';

throws-like 'class D is Int:D { }', X::Inheritance::Unsupported,
    message => /'Int:D does not support inheritance, so D cannot inherit from it'/;
throws-like 'class D does Real:U { }', X::Composition::NotComposable,
    message => /'Real:U is not composable, so D cannot compose it'/;
is EVAL('class D is Int:_ { }; D.new.^mro[1].^name'), 'Int', ':_ says nothing';

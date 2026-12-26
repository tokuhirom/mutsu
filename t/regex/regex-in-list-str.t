use Test;

# A regex in string context warns and is its name, empty for an anonymous one,
# and so it is as an element of a list.

plan 10;

my @warnings;
sub quietly(&code) {
    CONTROL { when CX::Warn { @warnings.push(.message); .resume } }
    code()
}

is quietly({ (/a/, 'b').join('-') }), '-b', 'an element of a joined list';
is @warnings.elems, 1, '... with one warning';
like @warnings[0], /'Regex object coerced to string'/, '... about the regex';
is quietly({ join(',', /a/, 2) }), ',2', 'the sub form';
is quietly({ [/a/, 1].Str }), ' 1', '.Str of a list';
is quietly({ "{[/a/, 1]}" }), ' 1', 'a list in a string';
is quietly({ /a/.join }), '', 'a regex joined alone';

my regex foo { a }
is quietly({ (&foo, 1).join(',') }), 'foo,1', 'a named regex is its name';
is (1, 'a/b').join(','), '1,a/b', 'other elements are unchanged';
is [/a/].raku, '[/a/]', '.raku keeps the source';

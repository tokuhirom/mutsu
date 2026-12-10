use Test;

# From the Path::Router distribution (`t/001_basic.t`: `day => (anon subset
# NumericDay of Int where * <= 31)`): an `anon`-scoped subset is a term whose
# value is the subset type, named but installed nowhere. It did not parse.
plan 8;

my $s = anon subset Small of Int where * < 10;
ok 3 ~~ $s, 'a value the predicate accepts matches';
nok 30 ~~ $s, 'a value the predicate rejects does not';
nok '3' ~~ $s, 'nor does a value of another type';
is $s.^name, 'Small', 'the subset keeps its name';

my %h = (day => (anon subset NumericDay of Int where * <= 31));
is %h<day>.^name, 'NumericDay', 'as a parenthesized term in a pair';
ok 12 ~~ %h<day>, 'and it checks values there';

throws-like 'anon subset Gone of Int where * > 0; Gone', X::Undeclared::Symbols,
    'the name is not installed';

is (anon subset NoOf where * eq 'x').^name, 'NoOf', 'without an of clause';

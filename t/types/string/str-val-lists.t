use Test;

# `val` converts a list element by element; `minmax` reads a Range in a `$`
# variable with `:by` too (#23707).

plan 27;

is val(("1", "2")).raku, '(IntStr.new(1, "1"), IntStr.new(2, "2"))', 'a List';
is val(["1", "2"]).raku, '(IntStr.new(1, "1"), IntStr.new(2, "2"))', 'an Array gives a List';
is val(["1", ["2", "x"]]).raku, '(IntStr.new(1, "1"), (IntStr.new(2, "2"), "x"))',
    'a nested Array';
is val(("1",)).raku, 'IntStr.new(1, "1")', 'a List of one';
is val(slip("1")).raku, 'slip(IntStr.new(1, "1"),)', 'a Slip of one';
is val(slip("1", "2")).raku, 'slip(IntStr.new(1, "1"), IntStr.new(2, "2"))', 'a Slip stays one';
is val("1", "a").raku, '(IntStr.new(1, "1"), "a")', 'several arguments';
is val(("1", "x"), "3").raku, '(IntStr.new(1, "1"), "x", IntStr.new(3, "3"))',
    'a list among several';
my @a = "1", "2";
is val(@a).raku, '(IntStr.new(1, "1"), IntStr.new(2, "2"))', 'an array variable';
nok val(@a) ~~ Array, 'no Array comes back';
my $l = ("1", "2");
is val($l).raku, '(IntStr.new(1, "1"), IntStr.new(2, "2"))', 'a List in a scalar';
is val(()).raku, '()', 'an empty List';
is val(slip()).raku, 'slip()', 'an empty Slip';

is val("12", :val-or-fail).raku, '12', ':val-or-fail gives the bare number';
is val("12", :!val-or-fail).raku, 'IntStr.new(12, "12")', ':!val-or-fail does not';
isa-ok val("x", :val-or-fail).exception, X::Str::Numeric, ':val-or-fail of no number';
nok val("x", :val-or-fail, :fail-or-nil).defined, ':fail-or-nil';
is val(IntStr.new(3, "4")).raku, 'IntStr.new(4, "4")', 'an allomorph is read as its string';

my @warned;
sub warned(&code) {
    CONTROL { when CX::Warn { @warned.push: .message; .resume } }
    code();
}
is warned({ val(5) }).raku, '5', 'an Int comes back';
is @warned, ['Value of type Int uselessly passed to val()'], 'with a warning';
is val("1" => "2").raku, '"1" => "2"', 'a Pair comes back';

my $r = 1..3;
is minmax($r, :by(-*)).raku, '1..3', 'minmax :by of a Range in a scalar';
is minmax(1..3, :by(-*)).raku, '3..1', 'and of one that is its elements';
is minmax($r, 9, :by(-*)).raku, '9..3', 'a Range beside another value is its endpoints';
is minmax((3, 1), 1..9, :by(-*)).raku, '3..1', 'and beside a list';
is minmax((3, 1, 2), :by(-*)).raku, '3..1', 'a List';
is minmax(1..3, 9, :by({ $^a cmp $^b })).raku, '1..9', ':by of two parameters';

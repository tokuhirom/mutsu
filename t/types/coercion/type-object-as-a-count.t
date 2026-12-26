use v6;
use Test;

# A type object as the count, the number or the text of a built-in (#24674):
# `my Int $n; @a.head($n)`. Checked against rakudo 2026.11.

plan 46;

my @warnings;
sub warned(&code) {
    @warnings = ();
    CONTROL { when CX::Warn { @warnings.push(.message.lines.head); .resume } }
    code()
}

my Int $n;
my Str $s;

# --- a number type is refused where it is compared ------------------------
for (
    head         => { (1, 2, 3).head($n) },
    tail         => { (1, 2, 3).tail($n) },
    pick         => { [1, 2, 3].pick($n) },
    roll         => { (1, 2, 3).roll($n) },
    combinations => { (1, 2, 3).combinations($n) },
    words        => { "a b".words($n) },
    lines        => { "a\nb".lines($n) },
    indent       => { "abc".indent($n) },
    substr       => { "abc".substr(1, $n) },
    log          => { 5.log($n) },
    exp          => { 5.exp($n) },
    base         => { 5.base($n) },
    round        => { 5.round($n) },
    polymod      => { 5.polymod($n) },
    'head()'     => { head($n, 1, 2) },
) {
    throws-like .value, X::Numeric::Uninitialized,
        "{.key} of an undefined Int", message => /'value of type Int in numeric context'/;
}
throws-like { (1, 2, 3).head(Rat) }, X::Numeric::Uninitialized, 'head of an undefined Rat';

# --- ... or by the coercion ------------------------------------------------
throws-like { (1, 2, 3).rotate($n) }, Exception, 'rotate', message => /'unbox a type object (Int) to int'/;
throws-like { (1, 2, 3).skip($n) }, X::Parameter::InvalidConcreteness, 'skip';
throws-like { (1, 2, 3).rotate($s) }, Exception, 'rotate(Str)',
    message => "Cannot create an Int from a 'Str' type object";
throws-like { (1, 2, 3).combinations(Num) }, Exception, 'combinations(Num)',
    message => "Cannot create an Int from a 'Num' type object";
throws-like { (1, 2, 3).rotate(Any) }, X::TypeCheck::Binding::Parameter, 'rotate takes a Cool';

# --- any other type warns and stands for 0 ---------------------------------
is-deeply warned({ (1, 2, 3).head(Any).List }), (), 'head(Any)';
is @warnings, ['Use of uninitialized value of type Any in numeric context'], '... with a warning';
is-deeply warned({ (1, 2, 3).skip(Cool).List }), (1, 2, 3), 'skip(Cool)';
is @warnings.elems, 1, '... with a warning';
is-deeply warned({ [1, 2, 3].rotate(Array).List }), (1, 2, 3), 'rotate(Array)';
is-deeply warned({ "a b".words($s).List }), (), 'words(Str)';
is-deeply warned({ "abc".chop(Any) }), 'abc', 'chop(Any)';
is-deeply warned({ (1, 2, 3).head(Nil).List }), (), 'head(Nil)';
is @warnings, ['Use of Nil in numeric context'], '... with a warning';
is-deeply (1, 2, 3).head(Whatever).List, (1, 2, 3), 'head(Whatever) is head(*)';

{
    my class Two { method Int { 2 } }
    is-deeply (1, 2, 3).skip(Two).List, (3,), 'a class of the program answers for itself';
}

# --- a text ---------------------------------------------------------------
is warned({ (1, 2, 3).join(Int) }), '123', 'join(Int)';
is @warnings, ['Use of uninitialized value of type Int in string context.'], '... with a warning';
throws-like { (1, 2, 3).join($s) }, Exception, 'join(Str)', message => /'type object (Str) to a str'/;
throws-like { "abc".split($s) }, Exception, 'split(Str)', message => /'type object (Str) to a str'/;
is-deeply warned({ "abc".split(Int).List }), ('', 'a', 'b', 'c', ''), 'split(Int)';

for <samecase samemark chomp batch index subst> -> $method {
    throws-like { ($method eq 'batch' ?? (1, 2) !! 'abc')."$method"($n) }, X::Multi::NoMatch,
        "$method takes no type object";
}

# --- repetitions ----------------------------------------------------------
is warned({ "abc" x $s }), '', 'x of an undefined Str';
is @warnings.elems, 1, '... with a warning';
throws-like { 1 xx $n }, X::Parameter::InvalidConcreteness, 'xx of an undefined Int';

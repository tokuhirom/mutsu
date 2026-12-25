use Test;

# The argument of `<:property(...)>` is an expression, evaluated while the
# regex matches, and the category classes agree with `.uniprop` (#23725).

plan 36;

my $category = "Ll";
ok  "a" ~~ /<:gc($category)>/, 'a variable names the category';
nok "A" ~~ /<:gc($category)>/, '... and it is not another one';
ok  "A" ~~ /<:!gc($category)>/, 'negated with !';
ok  "A" ~~ /<-:gc($category)>/, 'negated with -';
nok "a" ~~ /<-:gc($category)>/, 'negated with -, no match';
nok "" ~~ /<-:gc($category)>/, 'a negated test still needs a character';
ok  "a" ~~ /<:General_Category($category)>/, 'the long property name';
ok  "a" ~~ /<:gc("$category")>/, 'a string with a variable';
nok "a" ~~ /<:gc('$category')>/, 'a single-quoted string is text';
ok  "a" ~~ /<:gc("L" ~ "l")>/, 'an operator';
ok  "a" ~~ /<:gc(q[Ll])>/, 'another quote';

sub letter { "L" }
ok  "a" ~~ /<:gc(letter)>/, 'a sub call; L covers Ll';
nok "1" ~~ /<:gc(letter())>/, 'a sub call, no match';
my @categories = <Nd Ll>;
is ("ab12" ~~ /<:gc(@categories[0])>+/).Str, "12", 'an array element, quantified';
is "ab12".subst(/<:gc(@categories[0])>/, "x", :g), "abxx", 'in subst';
is ("ab12" ~~ m:g/<:gc(@categories[0])>/)>>.Str.join("|"), "1|2", 'with :g';

ok  "a" ~~ /<:gc(/^L/)>/, 'a regex smartmatches the value';
ok  "a" ~~ /<:gc(*.starts-with("L"))>/, 'so does a WhateverCode';
nok "a" ~~ /<:gc(<Ll Lu>)>/, 'a list is not one of its elements';
my $undefined;
ok  "a" ~~ /<:gc($undefined)>/, 'Any accepts every value';

my $script = "Latin";
ok  "a" ~~ /<:Script($script)>/, 'Script';
nok "あ" ~~ /<:sc($script)>/, 'sc';
my $number = 5;
ok  "5" ~~ /<:Numeric_Value($number)>/, 'Numeric_Value with a number';
ok  "5" ~~ /<:Numeric_Value(* > 4)>/, 'Numeric_Value with a condition';
nok "3" ~~ /<:Numeric_Value(* > 4)>/, '... that does not hold';
my $name = "LATIN SMALL LETTER A";
ok  "a" ~~ /<:name($name)>/, 'name';

ok  "a" ~~ /<?:gc($category)>/, 'zero-width';
nok "a" ~~ /<!:gc($category)>/, 'zero-width, negated';
is ("ba" ~~ /<+:gc($category)-[b]>/).Str, "a", 'in class arithmetic';

{
    my $wanted = "Ll";
    my $regex = rx/<:gc($wanted)>/;
    $wanted = "Nd";
    is ("a1" ~~ $regex).Str, "1", 'the variable is read when the regex matches';
}

grammar Chars {
    token TOP { <run("Ll")> <run("Nd")> }
    token run($category) { <:gc($category)>+ }
}
is Chars.parse("abc12")<run>>>.Str.join("|"), "abc|12", 'a token parameter';
nok Chars.parse("aBc12"), '... that does not match';

for 661, 1481, 8335 -> $code {
    my $char = $code.chr;
    ok $char ~~ /^<:gc($char.uniprop)>$/, "U+{$code.base(16)} has its own category";
}
ok 661.chr ~~ /<:Lo>/ && 1481.chr ~~ /<:Mn>/ && 8335.chr ~~ /<:Lm>/ && 0x378.chr !~~ /<:C>/,
    'the classes use the categories .uniprop reports';

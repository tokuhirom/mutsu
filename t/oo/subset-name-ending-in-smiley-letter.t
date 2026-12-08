use Test;

# A package-qualified type name whose last segment is `D`, `U` or `_` is a
# name, not a definedness smiley (Pod::To::Anything's
# `subset Pod::FormattingCode::U`, found by the REA-only ecosystem sweep).

plan 6;

subset Pod::FormattingCode::U of Pod::FormattingCode where *.type eq 'U';
role Renderer {
    multi method render(Pod::FormattingCode::U:D $ --> Str) { 'underline' }
    multi method render($ --> Str) { 'other' }
}
class R does Renderer { }
is R.new.render(Pod::FormattingCode.new(type => 'U')), 'underline',
    'a role method typed by the subset with a smiley';
is R.new.render(Pod::FormattingCode.new(type => 'B')), 'other', 'the subset still constrains';

subset Pod::U of Str where *.chars == 1;
role Short { method r(Pod::U $x) { $x } }
class S does Short { }
is S.new.r('a'), 'a', 'a role method typed by a name ending in ::U';

class Pod::D { method hi { 'hi' } }
my Pod::D $d .= new;
is $d.hi, 'hi', 'a typed variable of a class ending in ::D';

sub f(Int:D $x) { $x }
is f(3), 3, 'a real smiley still applies';
dies-ok { f(Int) }, 'and still rejects a type object';

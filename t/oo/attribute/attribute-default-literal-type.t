use Test;

# `is default(LITERAL)` of the wrong type is an attribute error, not a literal
# assigned to a variable (#24176).

plan 5;

throws-like 'class A1 { has Int $.a is default(1.5) }', X::TypeCheck::Attribute::Default, got => 1.5;
throws-like 'class A2 { has Int $!a is default(1.5) }', X::TypeCheck::Attribute::Default;
throws-like 'class A3 { has Num $.a is default(3) = 4e0 }', X::TypeCheck::Attribute::Default;
throws-like 'class A4 { has Int $.a = 1.5 }', Exception, message => /'Cannot assign a literal of type Rat'/;
lives-ok { EVAL 'class A5 { has Int $.a is default(3) = 4 }' }, 'a default of the type';

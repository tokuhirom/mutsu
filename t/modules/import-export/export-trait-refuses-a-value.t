use Test;

plan 5;

for 'my sub f is export(1) { }', 'my class A is export(1) { }', 
    'constant X is export(1) = 5' -> $code {
    try EVAL $code;
    ok ($!.?message // '').contains("Invalid value '1' of type 'Int' in trait 'is export'"), $code;
}
try EVAL 'my sub f is export("a") { }';
ok ($!.?message // '').contains("Invalid value 'a' of type 'Str' in trait 'is export'"), 'a string';
lives-ok { EVAL 'my module M { our sub f is export(:a, :b) { } }' }, 'tags';

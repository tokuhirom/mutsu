unit module RequireOurProto;
our proto sub greet(|) is export {*}
our multi sub greet(Str $name) is export { "hello $name" }
our multi sub greet(Int $n) is export { "number $n" }

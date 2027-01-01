module OurVarTraits {
    our Int %c;
    our Int @d is default(5);
    our Int $e is default(4);
    our @u is default(5);
    our %h is default(7);
    our Int &code;
    sub read-e is export { $e }
    sub reset-e is export { $e = Nil; $e }
    our sub code-now { &code }
}

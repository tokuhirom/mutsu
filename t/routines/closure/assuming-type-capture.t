use Test;

plan 7;

sub same'proto(::T, T $a, T $b) { $a.WHAT === $b.WHAT };
my &infix:<same-in-Int> = &same'proto.assuming(Int);
throws-like { 42 same-in-Int "42" }, X::TypeCheck::Binding,
    "infix alias from assuming preserves type-capture checks";

sub abc123 (| ($a,$b,$c,$o,$t,$th)) { $a,$b,$c,$o,$t,$th; }
my $primed = &abc123.assuming("a", "b", "c");
my \call = \(1, 2, 3);
my @got = $primed(|call);
is @got.raku, '["a", "b", "c", 1, 2, 3]',
  "capture slipping into primed subsignature keeps argument order";

sub foo(::T $a, T @b) { "$a:@b[]" }
is foo(42, my Int @ = 666,137), "42:666 137",
  "typed generic works on array parameters";

sub bar(::T $a, T %h) { "$a:%h<a b>" }
is bar(42, my Int % = :666a, :137b), "42:666 137",
  "typed generic works on hash parameters";

sub bar2(::T $a, Associative[T] $h) { "$a:$h<a b>" }
is bar2(42, my Int % = :666a, :137b), "42:666 137",
  "typed generic works on associative parameters";

# Rakudo 2026.11 refuses this one (RakuLaws lists it as broken there).
sub bar3(::T $a, Array[T] $b, :$c) { "$a:$b:$c" }
is &bar3.assuming(1, Array[Int].new(2))(:c(3)), "1:2:3",
  "a captured type inside a parameterization is not checked by .assuming";

sub bar4(::T $a, T :$c) { "$a:$c" }
is &bar4.assuming(1, :c(2))(), "1:2",
  "nor is a named argument of the captured type";

use v6;
use Test;

# A `start` block's frames are checked for whether they can reach an `await`
# (ADR-19820 §5.5) by walking the routines and methods they call. A call graph
# whose cycles run back through an earlier frame used to be walked again for
# every path into it -- here 2 ** 26 times -- so the `start` block never began
# (MCP's server tests hung, #20027): without the fix this file times out.

plan 1;

class Chain {
    method f1($n) { return 0 if $n <= 0; self.f2($n - 1) + self.g2($n - 1) }
    method g1($n) { return 0 if $n <= 0; self.f2($n - 1) + self.g2($n - 1) }
    method f2($n) { return 0 if $n <= 0; self.f3($n - 1) + self.g3($n - 1) }
    method g2($n) { return 0 if $n <= 0; self.f3($n - 1) + self.g3($n - 1) }
    method f3($n) { return 0 if $n <= 0; self.f4($n - 1) + self.g4($n - 1) }
    method g3($n) { return 0 if $n <= 0; self.f4($n - 1) + self.g4($n - 1) }
    method f4($n) { return 0 if $n <= 0; self.f5($n - 1) + self.g5($n - 1) }
    method g4($n) { return 0 if $n <= 0; self.f5($n - 1) + self.g5($n - 1) }
    method f5($n) { return 0 if $n <= 0; self.f6($n - 1) + self.g6($n - 1) }
    method g5($n) { return 0 if $n <= 0; self.f6($n - 1) + self.g6($n - 1) }
    method f6($n) { return 0 if $n <= 0; self.f7($n - 1) + self.g7($n - 1) }
    method g6($n) { return 0 if $n <= 0; self.f7($n - 1) + self.g7($n - 1) }
    method f7($n) { return 0 if $n <= 0; self.f8($n - 1) + self.g8($n - 1) }
    method g7($n) { return 0 if $n <= 0; self.f8($n - 1) + self.g8($n - 1) }
    method f8($n) { return 0 if $n <= 0; self.f9($n - 1) + self.g9($n - 1) }
    method g8($n) { return 0 if $n <= 0; self.f9($n - 1) + self.g9($n - 1) }
    method f9($n) { return 0 if $n <= 0; self.f10($n - 1) + self.g10($n - 1) }
    method g9($n) { return 0 if $n <= 0; self.f10($n - 1) + self.g10($n - 1) }
    method f10($n) { return 0 if $n <= 0; self.f11($n - 1) + self.g11($n - 1) }
    method g10($n) { return 0 if $n <= 0; self.f11($n - 1) + self.g11($n - 1) }
    method f11($n) { return 0 if $n <= 0; self.f12($n - 1) + self.g12($n - 1) }
    method g11($n) { return 0 if $n <= 0; self.f12($n - 1) + self.g12($n - 1) }
    method f12($n) { return 0 if $n <= 0; self.f13($n - 1) + self.g13($n - 1) }
    method g12($n) { return 0 if $n <= 0; self.f13($n - 1) + self.g13($n - 1) }
    method f13($n) { return 0 if $n <= 0; self.f14($n - 1) + self.g14($n - 1) }
    method g13($n) { return 0 if $n <= 0; self.f14($n - 1) + self.g14($n - 1) }
    method f14($n) { return 0 if $n <= 0; self.f15($n - 1) + self.g15($n - 1) }
    method g14($n) { return 0 if $n <= 0; self.f15($n - 1) + self.g15($n - 1) }
    method f15($n) { return 0 if $n <= 0; self.f16($n - 1) + self.g16($n - 1) }
    method g15($n) { return 0 if $n <= 0; self.f16($n - 1) + self.g16($n - 1) }
    method f16($n) { return 0 if $n <= 0; self.f17($n - 1) + self.g17($n - 1) }
    method g16($n) { return 0 if $n <= 0; self.f17($n - 1) + self.g17($n - 1) }
    method f17($n) { return 0 if $n <= 0; self.f18($n - 1) + self.g18($n - 1) }
    method g17($n) { return 0 if $n <= 0; self.f18($n - 1) + self.g18($n - 1) }
    method f18($n) { return 0 if $n <= 0; self.f19($n - 1) + self.g19($n - 1) }
    method g18($n) { return 0 if $n <= 0; self.f19($n - 1) + self.g19($n - 1) }
    method f19($n) { return 0 if $n <= 0; self.f20($n - 1) + self.g20($n - 1) }
    method g19($n) { return 0 if $n <= 0; self.f20($n - 1) + self.g20($n - 1) }
    method f20($n) { return 0 if $n <= 0; self.f21($n - 1) + self.g21($n - 1) }
    method g20($n) { return 0 if $n <= 0; self.f21($n - 1) + self.g21($n - 1) }
    method f21($n) { return 0 if $n <= 0; self.f22($n - 1) + self.g22($n - 1) }
    method g21($n) { return 0 if $n <= 0; self.f22($n - 1) + self.g22($n - 1) }
    method f22($n) { return 0 if $n <= 0; self.f23($n - 1) + self.g23($n - 1) }
    method g22($n) { return 0 if $n <= 0; self.f23($n - 1) + self.g23($n - 1) }
    method f23($n) { return 0 if $n <= 0; self.f24($n - 1) + self.g24($n - 1) }
    method g23($n) { return 0 if $n <= 0; self.f24($n - 1) + self.g24($n - 1) }
    method f24($n) { return 0 if $n <= 0; self.f25($n - 1) + self.g25($n - 1) }
    method g24($n) { return 0 if $n <= 0; self.f25($n - 1) + self.g25($n - 1) }
    method f25($n) { return 0 if $n <= 0; self.f26($n - 1) + self.g26($n - 1) }
    method g25($n) { return 0 if $n <= 0; self.f26($n - 1) + self.g26($n - 1) }
    method f26($n) { return 0 if $n <= 0; self.f1($n - 1) + self.g1($n - 1) }
    method g26($n) { return 0 if $n <= 0; self.f1($n - 1) + self.g1($n - 1) }
}

is await(start { Chain.new.f1(3) }), 0, 'a start block over a cyclic method call graph runs';

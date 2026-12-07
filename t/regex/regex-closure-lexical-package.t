use Test;

plan 6;

# A stored regex compiles its embedded code in the package where the literal
# was written, even when another package performs the match (ADR-0050 §8).
package A {
    our $r = rx/ <{ $?PACKAGE.^name }> /;
}

package B {
    sub matches() {
        ok 'A' ~~ $A::r, 'stored regex sees its declaring package';
        nok 'B' ~~ $A::r, 'the matching sub does not become the lexical package';
    }
    matches();
}

package C {
    our $r = rx:i/ <{ $?PACKAGE.^name }> /;
}

package D {
    ok 'C' ~~ $C::r, 'adverb-bearing regex retains its declaring package';
    nok 'D' ~~ $C::r, 'adverb-bearing regex ignores the matching package';
}

package E {
    our sub helper() { 'E' }
    our $r = rx/ <{ helper() }> /;
}

package F {
    our sub helper() { 'F' }
    sub matches() {
        ok 'E' ~~ $E::r, 'bare routine in regex code resolves in the defining package';
        nok 'F' ~~ $E::r, 'the matching package cannot replace the bare routine';
    }
    matches();
}

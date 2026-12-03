# Fixture for t/vm/scope/slang-parse-time-block-outer-lexical.t
# (ADR-19959 §7): the action of `hook { ... }` compiles the routine the
# production declares at parse time with `.meta-object`, as Qwiratry's
# `wrapper` does, and keeps the code object for the program to call.
use v6.e.PREVIEW;

my @code;

# The code object the `n`th production compiled.
sub minted($n) is export { @code[$n] }

our role HookGrammar {
    rule hook-def($declarator) {
        :my $*BLOCK;
        <.enter-block-scope('Sub')>
        $<body>=<blockoid>
        <.leave-block-scope>
    }
    token routine-declarator:sym<hook> {
        'hook' <.end-keyword> <hook-def=.key-origin('hook-def', 'hook')>
    }
}

our role HookActions {
    method routine-declarator:sym<hook>(Mu $/) {
        self.attach: $/, $<hook-def>.ast;
    }
    # The routine the production declares.
    method hook-def(Mu $/) {
        my $routine := $*BLOCK;
        $routine.replace-name(RakuAST::Name.from-identifier('_hook_' ~ +@code));
        $routine.replace-body($<body>.ast);
        self.attach: $/, $routine;
        @code.push: $routine.meta-object;
    }
}

use Slangify HookGrammar, HookActions;

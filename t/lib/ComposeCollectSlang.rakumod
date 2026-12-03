# Fixture for t/lang/parsing/slang-declarator-action-before-compose.t (#19948):
# a `routine-declarator` slang whose action registers each routine it
# declares, as Qwiratry's `mold` does (its roles are `our`, like Qwiratry's
# MoldActions). ComposeCollectHOW's package declarator takes the pending
# registrations when its package composes.
use nqp;
use experimental :rakuast;

my @pending;

# The routines registered since the last call, which this call clears.
sub take-pending() is export {
    my @taken = @pending;
    @pending = ();
    @taken
}

module ComposeCollectSlang {
    our role Grammar {
        token routine-declarator:sym<collected> {
            'collected' <.end-keyword> <method-def=.key-origin('method-def', 'method')>
        }
    }

    our role Actions {
        method routine-declarator:sym<collected>(Mu $/) {
            my $method = nqp::atkey($/.hash, 'method-def').ast;
            @pending.push: $method.name.canonicalize;
            self.DECLARATOR($/, $method);
        }
    }
}

sub EXPORT() {
    my $LANG := $*LANG;
    $LANG.define_slang('MAIN',
        $LANG.slang_grammar('MAIN').^mixin(ComposeCollectSlang::Grammar),
        $LANG.slang_actions('MAIN').^mixin(ComposeCollectSlang::Actions));
    Map.new
}

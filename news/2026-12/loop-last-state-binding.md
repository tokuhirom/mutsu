Loop `LAST` phasers now retain the loop body's state bindings when the
loop exits and restores surrounding lexicals. This fixes Search::Dict's
lookup tests, where two loops use the same state variable name.

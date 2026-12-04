use Test;
use lib 't/lib';
use FileDisplayFixture;

plan 7;

# A module's file is spelled, wherever Raku code sees it, with the name the
# module was loaded under appended (rakudo's `"/abs/Mod.rakumod (Mod)"`): its
# `$?FILE`, the `.file` of a frame running its code, and the location in a
# backtrace's text (#19244, maintainer decision 2026-12-04). The program's own
# file is spelled as it was invoked. Each expected value is rakudo 2026.11's.

my $suffix = 'FileDisplayFixture.rakumod (FileDisplayFixture)';

ok display-file().ends-with($suffix), '$?FILE in a module carries its name';
ok display-frame-file().ends-with($suffix), 'and so does callframe(0).file there';
ok $?FILE.ends-with('module-file-display-name.t'), "the script's own file does not";

try {
    display-dies();
    CATCH { default {
        my @frames = .backtrace.list.grep(*.subname eq 'display-dies');
        ok @frames[0].file.ends-with($suffix), "a backtrace frame of the module's code";
        ok .backtrace.Str.contains("$suffix line 7"), "the backtrace text";
    } }
}

# An `EVAL` a module routine runs is its own compilation unit: a frame of
# the code it runs is in `EVAL_<n>`, not in the module.
try {
    display-evals("do \{\n die 'in the eval' }");
    CATCH { default {
        my @evals = .backtrace.list.grep(*.file.starts-with('EVAL'));
        is @evals.map(*.line).join(','), '2,1', 'frames inside an EVAL a module ran';
        ok @evals[0].subname eq '', 'the innermost is the do block';
    } }
}

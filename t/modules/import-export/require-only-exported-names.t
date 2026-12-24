use Test;
use lib $?FILE.IO.parent(3).add("lib").Str;

# `require M <names>` imports what M exports by default, and refuses the rest
# (#23530).

plan 11;

sub missing-of(&code) {
    try code();
    $!.^name eq "X::Import::MissingSymbols" ?? $!.missing.join(" ") !! "no error: {$! // ""}";
}

is missing-of({ require RequireNames <&private>; }), "&private", "a routine that is not exported";
is missing-of({ require RequireNames <&ours>; }), "&ours", "an our routine";
is missing-of({ require RequireNames <&tagged>; }), "&tagged", "one exported under another tag";
is missing-of({ require RequireNames <$hidden>; }), '$hidden', "a variable";
is missing-of({ require RequireNames <Hidden>; }), "Hidden", "a class";
is missing-of({ require RequireNames <&public &private $hidden>; }), '&private $hidden', "all of them are named";
is missing-of({ require ::("RequireNames") <&private>; }), "&private", "of a module named at run time";
is missing-of({ require Test <&nosuch>; }), "&nosuch", "of a loaded module";

throws-like { require RequireNames <&private $hidden> }, X::Import::MissingSymbols,
    from => "RequireNames",
    message => "Trying to import from 'RequireNames', but the following symbols are missing: \&private, \$hidden";

{
    require RequireNames <&public $shown Shown>;
    is public() ~ $shown ~ Shown.name-of, "public5shown", "the exported ones are imported";
}
require RequireNames <&public>;
is public(), "public", "at file level too";

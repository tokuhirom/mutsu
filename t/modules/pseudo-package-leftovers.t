use Test;

# The leftovers of the pseudo packages (#23576): what `CORE::` holds, binds
# that name no variable, `strict` in a block, and computed names.

plan 37;

# ---- CORE:: holds types and terms ----
{
    ok CORE::<IO>:exists, 'CORE::<IO> exists';
    ok CORE::<True>:exists, 'CORE::<True> exists';
    nok CORE::<NoSuchThing>:exists, 'an unknown name does not';
    ok CORE::<IO> === IO, 'CORE::<IO> is the type';
    ok CORE::<True> === True, 'CORE::<True> is the value';
    ok CORE::<Less> === Less, 'CORE::<Less> is the enum value';
    is CORE::<pi>, pi, 'CORE::<pi> is the constant';
    ok ::("CORE::True") === True, '::("CORE::True")';
    ok ::("CORE")::("True") === True, '::("CORE")::("True")';
    ok CORE::.keys.grep('Broken' | 'IO' | 'Int').elems == 3, 'CORE::.keys lists them';
    my class Own { }
    nok CORE::<Own>:exists, "a class of one's own is not there";
}

# ---- binds through CALLER:: and OUTER:: ----
{
    my $y = 1;
    { $CALLER::y := 5 }
    is $y, 5, "a block's caller is the scope around it";
    my $z = 1;
    { CALLER::<$z> := 6 }
    is $z, 6, 'the same in the subscript form';

    sub by-name { $CALLER::nope := 3 }
    sub by-key { CALLER::<$nope> := 3 }
    sub by-array-key { CALLER::<@nope> := [3] }
    sub two-up { CALLER::CALLER::<$nope> := 3 }
    sub calls-two-up { two-up }
    my $missing = "Lexical with name '\$nope' does not exist in this frame";
    throws-like { by-name }, X::AdHoc, message => $missing, '$CALLER::nope := v is refused';
    throws-like { by-key }, X::AdHoc, message => $missing, 'CALLER::<$nope> := v is refused';
    throws-like { by-array-key }, X::AdHoc,
        message => "Lexical with name '\@nope' does not exist in this frame",
        'CALLER::<@nope> := v is refused';
    throws-like { calls-two-up }, X::AdHoc, message => $missing, 'and two callers up';
    throws-like { { OUTER::<$nope> := 3 } }, X::AdHoc, message => $missing,
        'OUTER::<$nope> := v is refused';
    throws-like { { $OUTER::nope := 3 } }, X::AdHoc, message => $missing,
        '$OUTER::nope := v is refused';
    my $own = 1;
    sub own-pad { CALLER::MY::<$own> := 8 }
    own-pad;
    is $own, 8, 'CALLER::MY::<$x> := v';
}

# ---- strict ends with its block ----
is EVAL('no strict; { use strict; 1 }; $lax = 1; $lax'), 1, 'use strict ends with a block';
is EVAL('no strict; if 1 { use strict }; $lax = 2; $lax'), 2, '... with the block of an if';
is EVAL('no strict; sub f { use strict; 3 }; f; $lax = 4; $lax'), 4, '... with a routine';
throws-like 'no strict; { use strict; $strict = 1 }', X::Undeclared, 'and holds inside it';
throws-like '{ no strict; $x9 = 3 }; { $y9 = 3 }', X::Undeclared, 'no strict ends with a block';

# ---- operator names with a backslash ----
is infix:<\<=>(3, 2), False, 'infix:<\<=>(…) is a call';
is infix:<\>>(3, 2), True, 'infix:<\>>(…) is a call';
is &infix:<<\<>>.name, 'infix:«<»', '&infix:<<\<>>';
{
    sub infix:<\<$\>>($a, $b) { "$a|$b" }
    is &infix:<\<$\>>.name, 'infix:<\<$\>>', "the name of an operator of one's own";
    is 1 <$> 2, '1|2', 'and its use';
}

# ---- packages with a computed name ----
{
    my constant word = 'Cword';
    my class ::(word) { method f { 42 } }
    is ::(word).f, 42, 'class ::(constant)';
    is Cword.f, 42, 'its name is a type';
    constant $role = 'Crole';
    role ::($role) { method g { 43 } }
    is (class { also does Crole }).g, 43, 'role ::($constant)';
    constant $pack = 'Cpack';
    package ::($pack) { our $x = 44 }
    is $Cpack::x, 44, 'package ::($constant)';
    module ::("Cmod") { our sub h { 45 } }
    is Cmod::h(), 45, 'module ::("literal")';
    constant $grammar = 'Cgram';
    grammar ::($grammar) { token TOP { \d+ } }
    is Cgram.parse("46").Str, '46', 'grammar ::($constant)';
    sub ::("csub") { 47 }
    is csub(), 47, 'sub ::("literal")';
}

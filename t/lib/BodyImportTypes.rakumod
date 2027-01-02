unit module BodyImportTypes;
constant AT is export = Hash;
role Par[::T] { method pn { T.^name } }
constant RT is export = Par;
my constant MT is export = Hash;
class Out { class In is export { }; constant OC is export = In; }
constant ST is export(:x) = Str;
subset Ev is export of Int where * %% 2;
constant EC is export = Ev;

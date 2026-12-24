# The pseudo packages reach the scopes they name

- `$CALLER::x := $y` binds the caller's variable to the container of `$y`, as
  `CALLER::<$x> := $y` does. It changed nothing before.
- `CORE::` and `SETTING::` hold the operators (`CORE::<&infix:<+>>`) and list
  them; `&CORE::f := $g`, `&::('CORE')::f := $g` and `$::('CORE')::_ := $v`
  bind into the setting.
- `::('DYNAMIC')::('$*x')` reads and assigns the dynamic variable, and
  `$DYNAMIC::x` finds only a variable without the twigil.
- `$UNIT::x` in a nested scope is the outermost variable of the file or `EVAL`.
- `@::($p)::name` and `%::($p)::name` parse. `&::("")` names no symbol (#23523).

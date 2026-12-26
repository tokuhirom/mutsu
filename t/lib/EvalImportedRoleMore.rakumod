unit module EvalImportedRoleMore;
role LW[::T] is export { method a { T.^name } }
constant Row is export = Array;

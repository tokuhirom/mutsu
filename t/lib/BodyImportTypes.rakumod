unit module BodyImportTypes;
role Named[::T] is export(:types, :DEFAULT) { method t { T.^name } }
class Box { has $.v }
constant BX is export = Box;
constant K is export = 7;
constant NT is export = Named;

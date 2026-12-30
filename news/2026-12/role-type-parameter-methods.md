# Role methods that use a type parameter in their body run on the light frame

A method such as `role R[::T] { method name { T.^name } }` ran on the general
method frame. It now runs on the light one, with the parameters of its
composition installed, unless its signature names a type parameter
(`method m(T $x)`, `--> T`) (#17228).

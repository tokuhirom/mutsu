# A named alias that spells a positional's name binds the alias

In a method such as `method new(Str $d = '', :d(:$dir) = $d || '.')`, the
alias `$dir` took the positional `$d`'s value whenever the method also has
its implicit `*%_`, so `C.new(dir => 'x')` ignored the `x`. The method binder
now seeds each local from its own parameter's position instead of looking it
up by name (#22825, Distribution::Extension::Updater).

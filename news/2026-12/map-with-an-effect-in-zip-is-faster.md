# `Z`, `X`, `zip` and `flat` over a `.map` with an effect are faster

`my @r = @a.map({ $n++; $_ }) Z @b` builds its rows in one go when the whole
result is read, instead of fetching each element through the lazy list.

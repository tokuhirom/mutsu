Implicit `for` topics now pass a bare value to `is rw` and sigilless callees
when the iterator yielded no writable container. This covers literal lists,
range literals with a mirrored topic slot, and bare values inside `.flat`.
Both `.flat` and `flat` preserve mutable Array element cells, so writes through
the loop topic update the source array.

Regression coverage: `t/control/for-bare-rw-source.t`.

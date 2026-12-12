# `does` composes a role named through an imported constant

`class Wrapped does WheelConvertible { ... }`, where `WheelConvertible` is an
exported `constant` aliasing a role from another compunit, died with "Method
'wheel-value' must be implemented by Wheel::Kernel::WheelConvertible". Class
registration resolved the constant to the role's real name in the parent list
but left the `does` list spelled as written, so the two no longer matched by
name and the role was read as an `is` pun, whose stub methods the role itself
then had to implement. Both lists are now resolved the same way, and the
`Wheel` distribution passes again (#21442).

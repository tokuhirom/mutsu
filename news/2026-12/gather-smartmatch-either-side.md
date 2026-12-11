# A `gather` on the right of a list smartmatch is compared element-wise

`$seq ~~ gather {...}` compared against the unread gather and answered
`False`, so two separate gathers taking the same values did not match. A
plain gather on either side of a list smartmatch is now read and compared
element by element, as rakudo does; a `lazy gather` is left unread. With this
fix all 13 test files of FileSystem::Parent 0.4.3 pass, as on rakudo (#21043).

# A junction answers Capture and new itself

Calling `any(1, 2).Capture` returns an empty Capture. Calling
`any(1, 2).new('all', [3, 4])` builds one junction, and a call
without the required arguments now reports the Junction constructor
signatures (#25256).

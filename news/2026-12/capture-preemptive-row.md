The native method entry now lets a row inspect receiver state before a pure
row of the same owner answers. `Mu.Capture` uses this path for public
accessors, channels, supplies, and collection keys that call user `Str`
methods. The separate VM `.Capture` dispatch check is removed.

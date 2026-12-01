# Regex subrules interpolate array parameters

An Array passed to a regex subrule's `@` parameter now remains bound while the
callee matches. Its elements act as alternatives in the callee's regex, and
code blocks see the same array. A later call reads later changes to the
argument instead of reusing the first call's alternatives.

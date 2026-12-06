# Route built-in iterator protocol calls through the native method entry

The built-in `Iterator` and `PredictiveIterator` protocol methods now reach
their registered owner rows through the common native method entry. This
removes the separate VM probe from both method-call opcodes while preserving
user method and wrapper precedence.

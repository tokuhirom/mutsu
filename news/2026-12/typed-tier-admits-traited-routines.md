- A sub declared with a trait (`is export`, `is pure`, `returns Int`, ...) runs on the typed tier (TRIR)
  again. The parser's record of the written traits stood as the first statement of the body, and the
  typed tier declined the whole routine for it, so no exported sub of any module had a typed body.

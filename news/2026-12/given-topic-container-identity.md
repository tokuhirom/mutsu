Container identity comparisons now distinguish a directly bound `given`
topic from a topic that aliases a Scalar. This fixes Image::RGBA's empty
text loader, which checks the topic against `IterationEnd`.

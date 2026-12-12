`Num.base` now uses the radix's default precision when digits are omitted,
undefined, or specified with `*`. For example, `pi.base(16)` produces
`3.243F6B`. This fixes the default table rendering in `Text::Table::List`.

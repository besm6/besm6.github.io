-- Copyright (c) 2026 Serge Vakulenko
-- SPDX-License-Identifier: MIT

-- GitHub reads \| in a table cell's code as |; pandoc keeps the backslash.
function Code(el)
  el.text = el.text:gsub("\\|", "|")
  return el
end

-- Typographie française (filtre Quarto) : espace insécable avant « : », « % » et « $ »,
-- espace fine insécable avant « ; ! ? », et à l'intérieur des guillemets « ».
-- Ainsi, aucun signe ne se retrouve seul en début de ligne.
local NBSP, NNBSP = "\u{00A0}", "\u{202F}"
local function fix(inlines)
  local out = pandoc.Inlines{}
  local i = 1
  while i <= #inlines do
    local el, nxt = inlines[i], inlines[i + 1]
    if el.t == "Space" and nxt and nxt.t == "Str" then
      local c = nxt.text:sub(1, 1)
      if c == ":" or c == "%" or c == "$" or nxt.text:sub(1, 2) == "\u{BB}" then
        out:insert(pandoc.Str(NBSP))
      elseif c == ";" or c == "!" or c == "?" then
        out:insert(pandoc.Str(NNBSP))
      else
        out:insert(el)
      end
    elseif el.t == "Str" and el.text:sub(-2) == "\u{AB}" and nxt and nxt.t == "Space" then
      out:insert(pandoc.Str(el.text .. NBSP)); i = i + 1
    else
      out:insert(el)
    end
    i = i + 1
  end
  return out
end
return { { Inlines = fix } }
